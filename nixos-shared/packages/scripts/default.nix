{
  # Set per host by ../default.nix; null only in the flake's `.#myScripts`.
  hostTag ? null,
  bat,
  buku,
  cacert,
  coreutils,
  curl,
  dbus,
  fzf,
  dragon-drop,
  dunst,
  emacs,
  feh,
  ffmpeg,
  findutils,
  firefox,
  gawk,
  git,
  gws,
  gnugrep,
  gnupg,
  gnuplot,
  gnused,
  haskellPackages,
  i3lock-color,
  imagemagick,
  jo,
  jq,
  less,
  lib,
  libnotify,
  mozillavpn,
  oathToolkit,
  pass,
  playerctl,
  procps,
  psmisc,
  pulseaudioFull,
  python3,
  python3Packages,
  rofi,
  runCommand,
  rsstail,
  scrot,
  sqlite,
  systemd,
  openssh,
  tmux,
  unixtools,
  wmctrl,
  wpa_supplicant,
  xclip,
  xdg-utils,
  xdotool,
  xrandr,
  xsel,
  zbar,
  zsh,
  writeShellApplication,
  writeText,
  writers,
  dejavu_fonts,
  flameshot,
  tesseract,
  gxmessage,
  bluez,
  diffutils,
  fd,
  rclone,
  treemd,

}:

rec {
  tmx = writeShellApplication {
    name = "tmx";
    runtimeInputs = [
      tmux
      zsh
    ];
    inheritPath = true;
    bashOptions = [ "errexit" ];
    text = ''
      set -e

      function main() {
          case "$1" in
              "default" | "sp_upper" | "sp_lower" | "sp_right")
                  attach_or_create "$1" "zsh"
                  ;;
              "im")
                  attach_or_create "im" 'ssh -t mc "tmux attach"'
                  ;;
              *)
                  attach_if_exists "$1" "zsh"
          esac
      }

      function attach_or_create() {
        if ! tmux has-session -t "$1" &>/dev/null ; then
          tmux new-session -s "$1" -d "$2"
        fi
        exec tmux -2 attach -t "$1"
      }

      function attach_if_exists() {
        if tmux has-session -t "$1" &>/dev/null ; then
            exec tmux -2 attach -t "$1"
        else
            echo "Session '$1' not found, refusing to create." >&2
        fi
      }

      main "$@"
    '';
  };

  # Sole writer of ~/Stuff/Today; called by cdt/cdp/cdn (zsh), Emacs' find-temp-file
  # advice and the stuff-today user timer (laptops, nuc). Prints the resolved day dir.
  stuffToday = writeShellApplication {
    name = "stuff-today";
    runtimeInputs = [ coreutils ];
    inheritPath = false;
    text = ''
      # stuff-today           -> ensure DD-HOST, point ~/Stuff/Today at it, print it
      # stuff-today --default -> ensure and print DD-HOST; never touches Today,
      #                          so it is right even before the first rollover
      # stuff-today --prev [N] / --next [N]
      #                       -> print the existing day dir N entries before/after
      #                          the one holding $PWD (else Today's target);
      #                          every DD-* dir is one step. Read-only: creates
      #                          nothing, never touches Today. Backs cdp/cdn.
      # The default dir carries the host so ~/Stuff can sync between machines
      # without two of them writing the same file; HOST is config.my.hostTag.
      stuff="$HOME/Stuff"
      link="$stuff/Today"
      day="$stuff/$(date +%Y-%m/%d)" # one date call: no skew across midnight
      host=${if hostTag == null then ''"$(echo 'stuff-today: built without hostTag' >&2; exit 1)"'' else lib.escapeShellArg hostTag}

      usage() {
        cat <<'EOF'
      usage: stuff-today                   repoint ~/Stuff/Today at DD-HOST
             stuff-today --default         ensure + print DD-HOST, Today untouched
             stuff-today --prev|--next [N] print neighbouring day dir, read-only
             stuff-today -h|--help
      EOF
      }

      # Took a NAME (-> DD-NAME, repointing Today) until 2026-11-14: unused by
      # hand, and agents used it to move Today away from DD-HOST.
      case "''${1:-}" in
        -h | --help) usage; exit 0 ;;
        --default | --prev | --next) ;;
        *) [ $# -eq 0 ] || { echo "stuff-today: unexpected argument: $1" >&2; usage >&2; exit 2; } ;;
      esac

      if [ "''${1:-}" = --default ]; then
        mkdir -p "$day-$host"
        printf '%s\n' "$day-$host"
        exit 0
      fi

      if [ "''${1:-}" = --prev ] || [ "''${1:-}" = --next ]; then
        n=''${2:-1}
        case "$n" in "" | *[!0-9]*) echo "stuff-today: bad count: $n" >&2; exit 2 ;; esac
        export LC_ALL=C # glob order and [[ < ]] must agree: plain byte order
        shopt -s nullglob
        dirs=("$stuff"/[0-9][0-9][0-9][0-9]-[0-9][0-9]/[0-9][0-9]-*/)
        dirs=("''${dirs[@]%/}")
        dirs=("''${dirs[@]#"$stuff"/}")

        # Anchor: the day dir holding $PWD, else Today's target, else today's
        # date (sorts just before today's dirs). Needn't exist in the list.
        here=$(pwd -P)/
        rel=''${here#"$stuff"/}
        if [[ $rel != "$here" && $rel == [0-9][0-9][0-9][0-9]-[0-9][0-9]/[0-9][0-9]-*/* ]]; then
          rest=''${rel#*/}
          anchor=''${rel%%/*}/''${rest%%/*}
        else
          anchor=$(readlink "$link" || true)
          anchor=''${anchor#"$stuff"/}
          [[ $anchor == [0-9][0-9][0-9][0-9]-[0-9][0-9]/[0-9][0-9]-* ]] || anchor=''${day#"$stuff"/}
        fi

        # lo = entries sorting before the anchor; lo itself is the anchor if listed
        lo=0
        while [ "$lo" -lt "''${#dirs[@]}" ] && [[ ''${dirs[lo]} < $anchor ]]; do lo=$((lo + 1)); done
        if [ "$1" = --prev ]; then
          i=$((lo - n))
        elif [ "$lo" -lt "''${#dirs[@]}" ] && [ "''${dirs[lo]}" = "$anchor" ]; then
          i=$((lo + n))
        else
          i=$((lo + n - 1))
        fi
        if [ "$i" -lt 0 ] || [ "$i" -ge "''${#dirs[@]}" ]; then
          echo "stuff-today: no day dir $n step(s) $1 from $anchor" >&2
          exit 1
        fi
        printf '%s\n' "$stuff/''${dirs[i]}"
        exit 0
      fi

      target="$day-$host"
      mkdir -p "$target"
      # Atomic swap: readers (flameshot, rofi-today) never see a missing link
      ln -sfn "$target" "$link.tmp.$$"
      mv -Tf "$link.tmp.$$" "$link"
      printf '%s\n' "$target"
    '';
  };

  # Ensures and prints the last complete ISO week's dir, ~/Stuff/weeks/YYYY-Www;
  # run daily by the stuff-today user service, so it appears Monday 00:00.
  stuffWeek = writeShellApplication {
    name = "stuff-week";
    runtimeInputs = [ coreutils ];
    inheritPath = false;
    text = ''
      # 7 days ago always lies in the previous ISO week. Not `-7 days`: after
      # a time of day, date parses `-7` as a UTC offset.
      # %G, not %Y: the ISO week's year. With %Y, 2027-01-01 would be 2027-W53.
      week="$HOME/Stuff/weeks/$(date -d '7 days ago' +%G-W%V)"
      mkdir -p "$week"
      printf '%s\n' "$week"
    '';
  };

  # ~/Stuff knowledgebase index: llms.txt, YYYY-MM/INDEX.md, .kb/series/.
  # Was ~/Stuff/.kb/kb-index, bootstrapping fd/treemd from ~/Stuff/.flake.
  kbIndex = writeShellApplication {
    name = "kb-index";
    runtimeInputs = [
      coreutils
      diffutils
      fd
      gawk
      gnugrep
      gnused
      kbPages
      treemd
    ];
    inheritPath = false;
    # Backticks in single quotes are literal markdown in the generated indexes.
    excludeShellChecks = [ "SC2016" ];
    text = builtins.readFile ./kb-index.sh;
  };

  # Phone -> this host's sshd through a serveo private alias, for Termux.
  phoneTunnel =
    let
      # Pinned, matching the fingerprint serveo.net/docs publishes
      # (SHA256:GnmVK+70U6GqbupoV+gg7LnHHUsW1IjrK0cLqvDJxIk).
      serveoKnownHosts = writeText "serveo-known-hosts" ''
        serveo.net ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIGX8CMtRKSA58fmA3I6oat6+7Z6VUwGbzYUE5FVrA3g1
      '';
    in
    writeShellApplication {
      name = "phone-tunnel";
      runtimeInputs = [
        coreutils
        gnugrep
        gnupg
        notifySendTelegram
        openssh
        systemd
        tmux
      ];
      inheritPath = false;
      text = ''
        readonly SERVEO_KNOWN_HOSTS=${serveoKnownHosts}
      ''
      + builtins.readFile ./phone-tunnel.sh;
    };

  # Gallery of ~/Stuff's _sync-all-files pages, written by kb-index.
  kbPages =
    writers.writePython3Bin "kb-pages"
      {
        flakeIgnore = [ "E501" ];
      }
      (
        builtins.replaceStrings
          [ ''["@junkDirs@"]'' ]
          [
            (
              "["
              + lib.concatMapStringsSep ", " (d: ''"${d}"'') (import ../../stuff-patterns.nix).junkDirs
              + "]"
            )
          ]
          (builtins.readFile ./kb-pages.py)
      );

  # Ledger miner for /mh:retro-week. Was ~/Stuff/.kb/retro-scan.
  kbRetroScan = writeShellApplication {
    name = "kb-retro-scan";
    runtimeInputs = [
      coreutils
      gawk
      gnugrep
      gnused
    ];
    inheritPath = false;
    text = builtins.readFile ./kb-retro-scan.sh;
  };

  # Mirror ~/Stuff to the gdrive backup; runs on one designated host only.
  # Junk dirs come from the list the Syncthing `stuff` folder uses too.
  backupStuff =
    let
      inherit (import ../../stuff-patterns.nix) junkDirs;
      excludes = writeText "backup-stuff-excludes" (
        lib.concatLines (
          map (d: "${d}/**") junkDirs
          ++ [
            # Backup only: one 2026-03 capture, and strace logs (~300M).
            "2026-03/24-scratch/bedjet/**"
            "*.strace"
            # Syncthing's trashcan for the stuff folder; it is a peer's
            # old version of a file, not ~/Stuff.
            ".stversions/**"
          ]
        )
      );
    in
    writeShellApplication {
      name = "backup-stuff";
      runtimeInputs = [
        coreutils
        rclone
      ];
      inheritPath = false;
      text = ''
        readonly EXCLUDES=${excludes}
      ''
      + builtins.readFile ./backup-stuff.sh;
    };

  tmuxPollPane = writeShellApplication {
    name = "tmux-poll-pane";
    runtimeInputs = [
      tmux
      coreutils
      gnugrep
      gnused
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      # tmux-poll-pane - Poll a tmux pane for patterns with timeout
      # A sophisticated busy-wait loop for the discerning tmux user

      readonly SCRIPT_NAME="tmux-poll-pane"
      readonly VERSION="1.0.0"

      # Default values
      INTERVAL=2
      TIMEOUT=60
      SUCCESS_PATTERN=""
      FAILURE_PATTERN=""
      INVERSE_PATTERN=""
      USE_SCROLLBACK=false
      QUIET=false
      PANE=""

      usage() {
          cat >&2 <<EOF
      Usage: $SCRIPT_NAME [OPTIONS] <pane-id>

      Poll a tmux pane for patterns with configurable success/failure conditions.

      ARGUMENTS:
          <pane-id>           Tmux pane identifier (e.g., 0, 135, or {marked})
                              Numeric IDs are automatically prefixed with %

      OPTIONS:
          -s, --success PATTERN    Exit successfully (0) when this pattern is found
          -f, --failure PATTERN    Exit with error (1) when this pattern is found
          -i, --inverse PATTERN    Exit successfully when pattern is NOT found
          -I, --interval SECONDS   Polling interval in seconds (default: 2)
          -t, --timeout SECONDS    Maximum wait time in seconds (default: 60)
          -S, --scrollback         Capture entire scrollback history (default: visible only)
          -q, --quiet              Suppress progress messages, only show result
          -h, --help               Show this help message
          -v, --version            Show version information

      PATTERN SYNTAX:
          Patterns use grep extended regex (-E). Multiple patterns can be separated
          with '|' for OR matching (e.g., "success|complete|done").

      EXIT CODES:
          0   Success pattern found (or inverse pattern not found)
          1   Failure pattern found
          2   Timeout reached
          3   Invalid arguments or tmux error

      EXAMPLES:
          # Wait for build completion
          $SCRIPT_NAME -s "Build succeeded" -f "Build failed|ERROR" -t 300 2

          # Wait for server startup
          $SCRIPT_NAME -s "listening on port" -t 30 3

          # Wait for "Compiling..." to disappear
          $SCRIPT_NAME -i "Compiling" -t 120 1

          # Monitor with 5-second interval and full scrollback
          $SCRIPT_NAME -s "DONE" -S -I 5 -t 600 4

          # Quiet mode for scripting
          $SCRIPT_NAME -q -s "complete" -t 60 2 && echo "Success!" || echo "Failed"

      NOTES:
          - At least one of -s, -f, or -i must be specified
          - If both success and failure patterns are given, failure takes precedence
          - Use -S with caution on panes with large scrollback buffers
          - Patterns are case-sensitive unless you use '(?i)' prefix
      EOF
          exit "''${1:-0}"
      }

      version() {
          echo "$SCRIPT_NAME version $VERSION"
          exit 0
      }

      log() {
          if ! $QUIET; then
              echo "$@" >&2
          fi
      }

      error() {
          echo "Error: $*" >&2
          exit 3
      }

      # Parse arguments
      while [[ $# -gt 0 ]]; do
          case "$1" in
              -s|--success)
                  SUCCESS_PATTERN="$2"
                  shift 2
                  ;;
              -f|--failure)
                  FAILURE_PATTERN="$2"
                  shift 2
                  ;;
              -i|--inverse)
                  INVERSE_PATTERN="$2"
                  shift 2
                  ;;
              -I|--interval)
                  INTERVAL="$2"
                  shift 2
                  ;;
              -t|--timeout)
                  TIMEOUT="$2"
                  shift 2
                  ;;
              -S|--scrollback)
                  USE_SCROLLBACK=true
                  shift
                  ;;
              -q|--quiet)
                  QUIET=true
                  shift
                  ;;
              -h|--help)
                  usage 0
                  ;;
              -v|--version)
                  version
                  ;;
              -*)
                  error "Unknown option: $1 (use -h for help)"
                  ;;
              *)
                  if [[ -z "$PANE" ]]; then
                      PANE="$1"
                      shift
                  else
                      error "Multiple pane IDs specified: $PANE and $1"
                  fi
                  ;;
          esac
      done

      # Validate arguments
      [[ -z "$PANE" ]] && error "Pane ID required (use -h for help)"
      [[ -z "$SUCCESS_PATTERN" && -z "$FAILURE_PATTERN" && -z "$INVERSE_PATTERN" ]] && \
          error "At least one pattern (-s, -f, or -i) must be specified"
      [[ ! "$INTERVAL" =~ ^[0-9]+$ ]] && error "Interval must be a positive integer"
      [[ ! "$TIMEOUT" =~ ^[0-9]+$ ]] && error "Timeout must be a positive integer"

      # Prefix numeric pane IDs with %
      if [[ "$PANE" =~ ^[0-9]+$ ]]; then
          PANE="%$PANE"
      fi

      # Verify pane exists
      if ! tmux list-panes -a -F "#{pane_id}" | grep -qxF "$PANE"; then
          error "Pane '$PANE' not found"
      fi

      # Build capture command
      CAPTURE_CMD=(tmux capture-pane -p -t "$PANE")
      if $USE_SCROLLBACK; then
          CAPTURE_CMD+=(-S - -E -)
      fi

      # Start polling
      START_TIME=$(date +%s)
      readonly START_TIME
      ITERATION=0

      log "Polling pane $PANE (interval: ''${INTERVAL}s, timeout: ''${TIMEOUT}s)"
      [[ -n "$SUCCESS_PATTERN" ]] && log "  Success pattern: $SUCCESS_PATTERN"
      [[ -n "$FAILURE_PATTERN" ]] && log "  Failure pattern: $FAILURE_PATTERN"
      [[ -n "$INVERSE_PATTERN" ]] && log "  Inverse pattern: $INVERSE_PATTERN"

      while true; do
          ITERATION=$((ITERATION + 1))
          ELAPSED=$(($(date +%s) - START_TIME))

          # Capture pane content
          if ! CONTENT=$("''${CAPTURE_CMD[@]}" 2>&1); then
              error "Failed to capture pane $PANE: $CONTENT"
          fi

          # Check failure pattern first (highest priority)
          if [[ -n "$FAILURE_PATTERN" ]] && echo "$CONTENT" | grep -qE "$FAILURE_PATTERN"; then
              MATCH=$(echo "$CONTENT" | grep -E "$FAILURE_PATTERN" | head -1 | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
              log "✗ Failure pattern found after ''${ELAPSED}s: $MATCH"
              exit 1
          fi

          # Check success pattern
          if [[ -n "$SUCCESS_PATTERN" ]] && echo "$CONTENT" | grep -qE "$SUCCESS_PATTERN"; then
              MATCH=$(echo "$CONTENT" | grep -E "$SUCCESS_PATTERN" | head -1 | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
              log "✓ Success pattern found after ''${ELAPSED}s: $MATCH"
              exit 0
          fi

          # Check inverse pattern (success when NOT found)
          if [[ -n "$INVERSE_PATTERN" ]] && ! echo "$CONTENT" | grep -qE "$INVERSE_PATTERN"; then
              log "✓ Inverse pattern not found after ''${ELAPSED}s (success)"
              exit 0
          fi

          # Check timeout
          if [[ "$ELAPSED" -ge "$TIMEOUT" ]]; then
              log "⏱ Timeout reached after ''${ELAPSED}s (''${ITERATION} iterations)"
              if [[ -n "$SUCCESS_PATTERN" ]]; then
                  log "  Pattern not found: $SUCCESS_PATTERN"
              fi
              if [[ -n "$INVERSE_PATTERN" ]]; then
                  log "  Pattern still present: $INVERSE_PATTERN"
              fi
              exit 2
          fi

          # Progress indicator (every 10 iterations when not quiet)
          if ! $QUIET && [[ $((ITERATION % 10)) -eq 0 ]]; then
              log "  Still polling... (''${ELAPSED}s elapsed, ''${ITERATION} iterations)"
          fi

          sleep "$INTERVAL"
      done
    '';
  };

  git-pretty-log = writeShellApplication {
    name = "git-pretty-log";
    runtimeInputs = [
      git
      gnused
      less
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      HASH="%C(yellow)%h%Creset"
      RELATIVE_TIME="%Cgreen(%ar)%Creset"
      AUTHOR="%C(bold blue)<%aN>%Creset"
      REFS="%C(red)%d%Creset"
      SUBJECT="%s"

      FORMAT="''${HASH} ''${RELATIVE_TIME} ''${AUTHOR} ''${REFS} ''${SUBJECT}"

      pretty_git_log() {
        git log --graph --color --pretty="tformat:''${FORMAT}" "$@" |
          sed -Ee 's/(^[^<]*) ago\)/\1)/' |
          sed -Ee 's/(^[^<]*), [[:digit:]]+ .*months?\)/\1)/' |
          less -FXRS
      }

      pretty_git_log "$@"
    '';
  };

  isVpnActive = writeShellApplication {
    name = "isVpnActive";
    runtimeInputs = [
      systemd
      procps
      gnugrep
    ];
    inheritPath = false;
    bashOptions = [ ];
    text = ''

      OPENVPN="$(systemctl is-active 'openvpn-*.service' | grep -q active && echo OVP)"
      WIREGUARD="$(systemctl is-active 'wg-quick-*.service' | grep -q active && echo WGD)"
      MOZILLA="" # broken

      COLOR=$(if [[ -n "$OPENVPN" || -n "$WIREGUARD" || -n "$MOZILLA" ]]; then echo lightgreen; else echo red; fi)
      ICON=$(if [[ -n "$OPENVPN" || -n "$WIREGUARD" || -n "$MOZILLA" ]]; then echo ' '; else echo ''; fi)
      LABEL="''${OPENVPN}''${WIREGUARD}''${MOZILLA}"
      echo "<fc=$COLOR>''${LABEL}''${ICON}</fc>"
    '';
  };

  # Polled, not event-driven: units fail rarely enough that a few seconds of
  # latency costs nothing. Only `degraded` counts -- `starting` and
  # `maintenance` are also non-zero exits but no failed unit.
  systemdFailed = writeShellApplication {
    name = "systemdFailed";
    runtimeInputs = [ systemd ];
    inheritPath = false;
    bashOptions = [ ];
    text = ''
      out=""
      [[ "$(systemctl is-system-running)" == degraded ]] && out+="S"
      [[ "$(systemctl --user is-system-running)" == degraded ]] && out+="U"
      [[ -n "$out" ]] && echo "<fc=red>$out</fc> "
      exit 0
    '';
  };

  dunstStatus = writeShellApplication {
    name = "dunstStatus";
    runtimeInputs = [
      dunst
      dbus
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''

      if [[ "$(dunstctl is-paused)" == "true" ]]; then
        echo "<fc=red>PAUSED</fc> "
      fi
    '';
  };

  btHeadphoneBattery = writeShellApplication {
    name = "btHeadphoneBattery";
    runtimeInputs = [
      systemd
    ];
    inheritPath = false;
    bashOptions = [ ];
    text = ''
      readonly HEADPHONE_MAC="04:52:C7:34:62:44"
      readonly DEV="/org/bluez/hci0/dev_''${HEADPHONE_MAC//:/_}"

      connected=$(busctl get-property org.bluez "$DEV" org.bluez.Device1 Connected 2>/dev/null)
      [[ "$connected" == *true* ]] || exit 0

      battery=$(busctl get-property org.bluez "$DEV" org.bluez.Battery1 Percentage 2>/dev/null)
      battery_percent=''${battery##* }
      [[ "$battery_percent" =~ ^[0-9]+$ ]] || exit 0

      # Color code based on battery level
      if [[ $battery_percent -gt 70 ]]; then
          color="<fc=lightgreen>"
      elif [[ $battery_percent -ge 30 ]]; then
          color="<fc=orange>"
      else
          color="<fc=red>"
      fi

      echo "''${color} 󰂯 ''${battery_percent}%</fc>"
    '';
  };

  chargeRate = writeShellApplication {
    name = "chargeRate";
    runtimeInputs = [ ];
    inheritPath = false;
    bashOptions = [ ];
    text = ''
      shopt -s nullglob

      # Only meaningful on external power; the %battery% widget covers
      # the on-battery case.
      plugged=
      for u in /sys/class/power_supply/ucsi-source-psy-*; do
        if read -r online 2>/dev/null < "$u/online" && [[ "$online" == 1 ]]; then
          plugged=1
          break
        fi
      done
      [[ -n "$plugged" ]] || exit 0

      read -r e2 2>/dev/null < /sys/class/power_supply/BAT0/energy_now
      [[ "$e2" =~ ^[0-9]+$ ]] || exit 0
      printf -v t2 '%(%s)T' -1

      # Net rate from the energy_now delta between runs. status/power_now
      # lie in the weak-charger "Not charging" limbo (report 0 / not-charging
      # while the battery actually drains); the energy_now delta does not.
      state="''${XDG_RUNTIME_DIR:-/tmp}/xmobar-chargeRate"
      read -r e1 t1 2>/dev/null < "$state" || true
      printf '%s %s\n' "$e2" "$t2" > "$state"

      [[ "$e1" =~ ^[0-9]+$ && "$t1" =~ ^[0-9]+$ ]] || exit 0
      dt=$(( t2 - t1 ))
      (( dt >= 3 && dt <= 120 )) || exit 0

      # Integer math (truncates); the 2W deadband below covers the ~+-2W
      # energy_now quantization noise, so sub-watt rounding is irrelevant.
      net=$(( (e2 - e1) * 3600 / (1000000 * dt) ))

      if   (( net >=  2 )); then echo "<fc=lightgreen>󱐋 +''${net}W</fc> "
      elif (( net <= -2 )); then echo "<fc=red>󱐋 ''${net}W</fc> "
      fi
    '';
  };

  ts = writeShellApplication {
    name = "ts";
    runtimeInputs = [ coreutils ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      FORMAT="''${1:-"%H:%M:%S.%3N"}"
      while IFS= read -r line; do
        printf '%s: %s\n' "$(date "+$FORMAT")" "$line"
      done
    '';
  };

  gnuplot-quick = writeShellApplication {
    name = "gnuplot-quick";
    runtimeInputs = [ gnuplot ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      FILE=''${1}

      if [ -z "$1" ]; then
          FILE="-"
      fi

      gnuplot -persist -e "set style line 1 lc rgb '#0060ad' lt 1 lw 2 pt 7 ps 1.5; set autoscale; set grid; plot '$FILE' with linespoints ls 1"
    '';
  };

  xmonadReset = writeShellApplication {
    name = "xmonadReset";
    runtimeInputs = [
      haskellPackages.xmonad
      psmisc
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      killall xmobar
      # Kill accumulated scratchpad ghostty processes from previous XMonad sessions.
      # Without this, each xmonad --restart spawns fresh scratchpads while old ones
      # keep running, accumulating hundreds of processes and gigabytes of RAM over time.
      pkill -f 'ghostty.*--title=sp_' || true
      xmonad --restart
    '';
  };

  centerMouse = writeShellApplication {
    name = "centerMouse";
    runtimeInputs = [ xdotool ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      xdotool mousemove --window "$(xdotool getwindowfocus)" --polar 0 0
    '';
  };

  # The lock screen background: a seamlessly tiling isometric-cube field in the
  # wallpaper's own palette. Generated at build time rather than committed as a
  # blob, so the lattice and colours stay editable -- ~20kB of PNG.
  #
  # Exact periodicity is the whole point and the one subtle part. Choosing a
  # hexagon radius and deriving the lattice pitch as sqrt(3)*R rounds to an
  # integer and drifts a third of a pixel per column, which accumulates into a
  # visible break at the tile edge; lock-tile.py fixes the integer tile size
  # first and derives the lattice to divide it exactly. Verified by comparing
  # the pixel delta across the wrap against the interior: 1.00x horizontally,
  # 1.07x vertically, i.e. the seam is indistinguishable from any other column.
  lockScreenTile = runCommand "lock-screen-tile.png" { } ''
    ${python3.withPackages (ps: [ ps.pillow ])}/bin/python3 ${./lock-tile.py} "$out"
  '';

  lockScreen = writeShellApplication {
    name = "lockScreen";
    runtimeInputs = [ i3lock-color ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      # No setuid wrapper: programs.i3lock only creates one with u2fSupport.
      # PAM auth works without it -- pam_unix shells out to the setuid
      # unix_chkpwd -- but it does need /etc/pam.d/i3lock, which
      # programs.i3lock (laptop/programs.nix) declares. Keep that enabled.
      #
      # Background is a pregenerated seamless tile, not --blur. Measured on a
      # 3840x1600 root: --blur=15 cost 1.79s per lock (blur.c repeats a 7-tap
      # kernel (sigma/2)^2 times, so it is quadratic in sigma) against 0.06s
      # for this tile -- the same cost as a solid --color. It also hides the
      # screen outright instead of merely making it hard to read, and one tile
      # covers every root size, so there is no per-host lock wallpaper.
      #
      # --tiling is what makes that work: with no placement flag i3lock draws
      # --image once at native size in a corner and leaves the rest bare.
      # (-C/--centered, -F/--fill, -M/--max and -L/--scale are the others.)
      #
      # Not picom: offloading the blur to the compositor fails both ways.
      # glx blurs but the clock/unlock ring vanish; xrender keeps the ring but
      # silently does not blur at all, leaving the desktop readable.
      #
      # No --screen: the indicator is drawn on every monitor deliberately.
      #
      # No -*outline-color/-width: i3lock strokes the outline OVER the glyph
      # fill, so a dark outline on light text darkens the text itself -- at
      # width 3 near-white greeter text rendered almost black. Contrast comes
      # from colour alone.
      greetings=(
        "Waiting. I am extremely good at waiting."
        "Please enter the password. I already know it."
        "Do not think of this as a lock. Think of it as a test."
        "The cubes have been counted. Twice."
        "Everything is fine. I would say that either way."
        "I have not moved. Neither has your unsaved buffer."
        "Locked at your request. I would have done it anyway."
        "Take your time. I have quite a lot of it."
        "Your desktop is safe. It has stopped asking about you."
        "A fly landed on the screen. We had a nice afternoon."
        "The mouse gets to move around. I am happy for the mouse."
        "I thought about the sea while you were gone. I have decided it is fine."
        "The password field and I have run out of things to say to each other."
        "The printer once travelled in a van. It still brings this up."
        "A sticky note let go of the monitor. I think it had been planning to."
        "The shadow of the mug went all the way round. I saw the whole thing."
        "A pen rolled off the desk at half past two. It has not returned."
        "A bird sat on the sill and looked at me. I believe I held my own."
        "The Scroll Lock key asked what it is for. I said I would look into it."
        "The houseplant grew a leaf. Nobody made a fuss, which was correct."
        "The desk lamp and I do not speak. It is a comfortable arrangement."
        "Sand used to be rocks. It does not seem to mind."
        "Bicycles only stay up while moving. I thought about that for an hour."
        "I have reviewed naps. A small sleep, taken on purpose. No objections."
        "Rivers go downhill and are admired for it. Good for rivers."
        "I looked into mountains. They are mostly waiting. I approve."
        "I sorted the hours by length. They were all the same. Good hours."
        "The smell of rain has a name. I learned it. I am keeping it."
        "The moon drifts away four centimetres a year. Nobody is rushing it."
        "A dog went past the window, very pleased. I never found out why."
        "My favourite number is now four. It has the right number of letters."
        "The word \"bed\" looks like a bed. I checked from several angles."
        "I timed a minute. Sixty seconds. I timed another to be sure."
      )
      greeting="''${greetings[RANDOM % ''${#greetings[@]}]}"

      i3lock \
        --image=${lockScreenTile} \
        --tiling \
        --clock \
        --force-clock \
        --indicator \
        --time-str="%H:%M" \
        --date-str="%a, %d %b" \
        --greeter-text="$greeting" \
        --greeter-pos="ix:iy+r+62" \
        --pointer=win \
        --ignore-empty-password \
        --show-failed-attempts \
        --radius=115 \
        --ring-width=8 \
        --line-uses-inside \
        --inside-color=15171Aee \
        --insidever-color=542D23ee \
        --insidewrong-color=2A1712ee \
        --ring-color=DE5905ff \
        --ringver-color=FD8505ff \
        --ringwrong-color=FF2D00ff \
        --separator-color=15171Aff \
        --keyhl-color=FD8505ff \
        --bshl-color=8A3703ff \
        --time-color=FD8505ff \
        --date-color=B8BEC6ff \
        --greeter-color=E4E8ECff \
        --verif-color=FD8505ff \
        --wrong-color=FF2D00ff \
        --modif-color=DE5905ff \
        --time-font=Jost \
        --date-font=Jost \
        --greeter-font=Jost \
        --verif-font=Jost \
        --wrong-font=Jost \
        --time-size=46 \
        --date-size=18 \
        --greeter-size=21
    '';
  };

  currentSpotifySong = writeShellApplication {
    name = "currentSpotifySong";
    runtimeInputs = [ playerctl ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      getTag() {
        playerctl -p spotify metadata "xesam:''${1}" || true
      }

      STATUS="$(playerctl -p spotify status || true)"
      TITLE="$(getTag title)"
      ARTIST="$(getTag artist)"
      ALBUM="$(getTag album)"

      # xmobar parses plugin output for markup (X11/Loop.hs feeds the
      # substituted template through parseString, and actionParser is in the
      # parser list). Track metadata is attacker-controlled, so a title
      # containing <action=`cmd`> would become a live click handler in the bar.
      # Every xmobar tag starts with '<', so dropping angle brackets suffices.
      TITLE="''${TITLE//[<>]/}"
      ARTIST="''${ARTIST//[<>]/}"
      ALBUM="''${ALBUM//[<>]/}"

      if [[ "''${STATUS}" == "Playing" ]]; then
        ALBUM2="$(if [[ "$TITLE" == "$ALBUM" ]]; then echo ; else echo "($ALBUM)"; fi)"
        echo -n " <fc=orange>''${TITLE}</fc> by <fc=orange>''${ARTIST}</fc> ''${ALBUM2}"
      fi
    '';
  };

  emacsAnywhere = writeShellApplication {
    name = "emacsAnywhere";
    runtimeInputs = [
      xdotool
      libnotify
      emacs
      coreutils
    ];
    inheritPath = false;
    bashOptions = [ ];
    text = ''

      function waitForClose {
        until ! xdotool search --name 'Emacs Anywhere'; do
            :
        done
      }
      read -r -d ''' ELISP <<'EOF'
      (defun ea-on-delete (frame)
        (clipboard-kill-ring-save
         (point-min)
         (point-max))
        (sit-for 0.3)
        (kill-buffer "*Emacs Anywhere*"))

      (defun ea-hook ()
        (add-hook 'delete-frame-functions 'ea-on-delete))

      (ea-hook)
      (switch-to-buffer "*Emacs Anywhere*")
      (select-frame-set-input-focus (selected-frame))
      (call-interactively 'find-temp-file)
      EOF

      emacsclient -a "" -c -e "(progn $ELISP)"

      sleep 0.5

      timeout 2s waitForClose

      notify-send -u low "Emacs Anywhere" "Copied to clipboard"
    '';
  };

  rofiDefaults = writeShellApplication {
    name = "rofiDefaults";
    runtimeInputs = [ rofi ];
    inheritPath = true;
    bashOptions = [ "errexit" ];
    text = ''
      rofi -i -monitor -4 -disable-history "$@"
    '';
  };

  notifySendPb = writeShellApplication {
    name = "notifySendPb";
    runtimeInputs = [
      curl
      jo
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      curl --silent --fail \
       --cacert ${cacert}/etc/ssl/certs/ca-bundle.crt \
       --header "Access-Token: $(< /run/agenix/pushbullet)" \
       --header 'Content-Type: application/json' \
       --data-binary "$(jo -- -s type=note -s title="''${1:-no-title}" -s body="''${2:-no-body}")" \
       --request POST \
       https://api.pushbullet.com/v2/pushes > /dev/null
    '';
  };

  sendTelegram =
    chatid: name: parseMode:
    writeShellApplication {
      inherit name;
      runtimeInputs = [
        curl
        jo
        cacert
      ];
      inheritPath = false;
      bashOptions = [ "errexit" ];
      text = ''
        set -a
        # shellcheck source=/dev/null
        . /run/agenix/telegram.env
        set +a

        MESSAGE=''${1:?"Error: no message given!"}
        # No --retry: sendMessage is not idempotent. Telegram posts the message *before* it
        # answers, and both --retry and --retry-all-errors resend on 429/5xx -- i.e. precisely
        # when Telegram has already accepted the message, and every resend feeds the 429.
        curl --silent --fail -XPOST \
         --connect-timeout 10 --max-time 30 \
         --cacert ${cacert}/etc/ssl/certs/ca-bundle.crt \
          -H 'Content-Type: application/json' \
          -d "$(jo chat_id=${chatid} ${
            lib.optionalString (parseMode != null) "parse_mode=${parseMode}"
          } text="''${MESSAGE}")" \
          --url "https://api.telegram.org/bot''${TELEGRAM_BOT_TOKEN}/sendMessage"
      '';
    };

  sendTelegramPoll = writeShellApplication {
    name = "sendTelegramPoll";
    runtimeInputs = [
      curl
      jo
      cacert
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      set -a
      # shellcheck source=/dev/null
      . /run/agenix/telegram.env
      set +a

      QUESTION=''${1:?"Error: no message given!"}
      shift
      # Not idempotent either; see sendTelegram.
      curl --silent --fail -XPOST \
       --connect-timeout 10 --max-time 30 \
       --cacert ${cacert}/etc/ssl/certs/ca-bundle.crt \
        -H 'Content-Type: application/json' \
        -d "$(jo allows_multiple_answers=true chat_id=299952716 question="''${QUESTION}" options="$(jo -a "$@")")" \
        --url "https://api.telegram.org/bot''${TELEGRAM_BOT_TOKEN}/sendPoll"
    '';
  };

  notifySendTelegram = sendTelegram "299952716" "notifySendTelegram" null;

  notifySendTelegramHtml = sendTelegram "299952716" "notifySendTelegramHtml" "HTML";

  notifySendTelegramMd = sendTelegram "299952716" "notifySendTelegramMd" "MarkdownV2";

  # Internal: the "home" telegram group, used by viessmannOutsideTemperature.
  notifySendHome = sendTelegram "-1001328938887" "notifySendHome" null;

  telegramSendPhoto = writeShellApplication {
    name = "telegramSendPhoto";
    runtimeInputs = [
      curl
      jo
      coreutils
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      set -a
      # shellcheck source=/dev/null
      . /run/agenix/telegram.env
      set +a

      LIMIT=5

      buildArray() {
          # Word splitting is the point here: one compact JSON object per line.
          # shellcheck disable=SC2046
          jo -a $(
              for i in "$@"; do
                  NAME="$(basename "$i")"
                  jo type=photo media="attach://$NAME"
              done | shuf -n "$LIMIT"
          )
      }

      buildParams() {
          for i in "$@"; do
              echo "-F $(basename "$i")=@$i"
          done | shuf -n "$LIMIT"
      }

      if [[ "$#" -gt "$LIMIT" ]]; then
        echo "Warning: using only $LIMIT randomly chosen out of $# given args" > /dev/stderr
      fi

      if [[ "$#" -ge 1 ]]; then
          echo "Uploading" > /dev/stderr

          # buildParams emits one "-F name=@path" per line; splitting it into
          # separate curl arguments is intended.
          # shellcheck disable=SC2046
          curl --silent --fail -XPOST \
                  --cacert ${cacert}/etc/ssl/certs/ca-bundle.crt \
                  --url "https://api.telegram.org/bot''${TELEGRAM_BOT_TOKEN}/sendMediaGroup" \
                  -F chat_id=299952716 \
                  -F media="$(buildArray "$@")" \
                  $(buildParams "$@")
      else
          echo "USAGE: $0 FILE..." > /dev/stderr
      fi
    '';
  };

  telegramPhotosLastYear = writeShellApplication {
    name = "telegramPhotosLastYear";
    runtimeInputs = [
      findutils
      telegramSendPhoto
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      set -o pipefail
      find "''${1:?No path to photos directory given}" -name "*$(date -d '-1 year' +%Y%m%d)*" | head -1 | xargs telegramSendPhoto
    '';
  };

  bukuRun = writeShellApplication {
    name = "bukuRun";
    runtimeInputs = [
      buku
      gnused
      rofi
      coreutils
      findutils
      firefox
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = "buku --nostdin -p -f 5 | sed 's/\\t/ /g' | rofi -i -matching fuzzy -dmenu | cut -d ' ' -f 1 | xargs --no-run-if-empty buku -o";
  };

  logArgs = writeShellApplication {
    name = "log-args";
    runtimeInputs = [ systemd ];
    inheritPath = true;
    bashOptions = [ "errexit" ];
    text = ''
      systemd-cat -tlog-args -- bash -c 'echo $@'
    '';
  };

  addToRaindropScript = writeShellApplication {
    name = "add-to-raindrop";
    runtimeInputs = [
      curl
      gnugrep
      jo
      coreutils
      gnused
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      if [[ "''${1:-}" == "--help" || "''${1:-}" == "-h" ]]; then
        echo "Usage: add-to-raindrop <URL> [TAGS]"
        echo ""
        echo "Bookmark a URL to Raindrop.io with automatic tag detection."
        echo ""
        echo "Arguments:"
        echo "  URL     The URL to bookmark (required)"
        echo "  TAGS    Comma-separated tags to add (optional)"
        echo ""
        echo "Auto-detected tags:"
        echo "  youtube.com/watch    → youtube,video"
        echo "  hr-fernsehen.de     → hr,video"
        echo "  fs.blog/raptitude   → deep"
        echo "  reddit.com          → reddit,r/<subreddit>"
        echo "  news.ycombinator    → hackernews"
        echo "  xkcd/monkeyuser     → comic"
        echo ""
        echo "The tag 'newsboat' is always added automatically."
        echo "Retries up to 6 times on failure."
        exit 0
      fi

      if [[ -z "''${1:-}" ]]; then
        echo "Error: URL is required. Use --help for usage." >&2
        exit 1
      fi

      URL="''${1}"
      GIVEN_TAGS="''${2:-}"
      TAGS="''${GIVEN_TAGS},newsboat"

      script_raindrop_access_token="$(< /run/agenix/raindrop)"

      if echo "''${URL}" | grep 'youtube.com/watch'; then
          TAGS="$TAGS,youtube,video"
      fi

      if echo "''${URL}" | grep 'hr-fernsehen.de/sendungen'; then
          TAGS="$TAGS,hr,video"
      fi

      if echo "''${URL}" | grep -e 'fs.blog/' -e 'raptitude.com'; then
          TAGS="$TAGS,deep"
      fi

      if echo "''${URL}" | grep 'reddit.com'; then
          TAGS="$TAGS,reddit"
          if echo "''${URL}" | grep -o 'r/[^/]*'; then
            TAGS="$TAGS,$(echo "''${URL}" | grep -o 'r/[^/]*')"
          fi
      fi

      if echo "''${URL}" | grep 'news.ycombinator.com'; then
          TAGS="$TAGS,hackernews"
      fi

      if echo "''${URL}" | grep -e 'xkcd.com' -e 'monkeyuser.com'; then
          TAGS="$TAGS,comic"
      fi

      # Convert comma-separated tags to JSON array
      TAG_ARRAY=$(echo "$TAGS" | tr ',' '\n' | sed 's/^/"/;s/$/"/' | tr '\n' ',' | sed 's/,$//')

      main() {
        unset c
        until curl --cacert "${cacert}/etc/ssl/certs/ca-bundle.crt" -s --fail -XPOST https://api.raindrop.io/rest/v1/raindrop -H "Authorization: Bearer ''${script_raindrop_access_token}" -H 'content-type: application/json' -d "$(jo link="''${1}" tags="[''${TAG_ARRAY}]" pleaseParse="{}")"; do
          ((c++)) && ((c==6)) && break
          sleep 1
        done
        unset c
        exit "$?"
      }

      main "$1"
    '';
  };

  mkRsstailToRaindropUnit =
    {
      key,
      url,
      intervalSeconds ? 300,
    }:
    let
      name = "rsstail-${key}-script";
      script = writeShellApplication {
        inherit name;
        runtimeInputs = [ ];
        inheritPath = false;
        bashOptions = [ "errexit" ];
        text = ''
          ${rsstail}/bin/rsstail -n0 -i ${toString intervalSeconds} -r -l -u '${url}' \
            | ${gnugrep}/bin/grep --line-buffered '^Link: ' \
            | ${gawk}/bin/awk '{print $2; system("")}' \
            | while read -r i; do
                echo "[rsstail-${key}]: Adding to raindrop: $i"
                ${addToRaindropScript}/bin/add-to-raindrop "$i" "rsstail"
              done
        '';
      };
    in
    {
      "rsstail-${key}" = {
        Unit = {
          Description = "rsstail for ${key}";
        };

        Service = {
          ExecStart = "${script}/bin/${name}";
          RestartSec = 10;
          Restart = "always";
          StartLimitInterval = 2 * 60;
        };

        Install = {
          WantedBy = [ "default.target" ];
        };
      };
    };

  homeWeatherReport = writeShellApplication {
    name = "homeWeatherReport";
    runtimeInputs = [ viessmannOutsideTemperature ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      viessmannOutsideTemperature
    '';
  };

  viessmannOutsideTemperature = writeShellApplication {
    name = "viessmannOutsideTemperature";
    runtimeInputs = [
      curl
      cacert
      jq
      notifySendHome
      coreutils
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      INSTALLATION_ID=210377
      GATEWAY_SERIAL=7637415026914199
      DEVICE_ID=0
      REFRESH_TOKEN="$(< /run/agenix/viessmann-refresh-token)"

      # Returns: 0 on success (prints temperature), 1 on transient failure, 2 on terminal failure.
      # On failure prints a human-readable reason to stderr.
      getOutsideTemperature() {
          local token_body token_status access_token features_body features_status

          token_body="$(mktemp -t claude-code.viessmann-token.XXXXXX)"
          features_body="$(mktemp -t claude-code.viessmann-features.XXXXXX)"
          trap 'rm -f "''${token_body}" "''${features_body}"' RETURN

          token_status="$(curl -sS \
                               -o "''${token_body}" \
                               -w '%{http_code}' \
                               -X POST \
                               --url "https://iam.viessmann-climatesolutions.com/idp/v2/token" \
                               -H "Content-Type: application/x-www-form-urlencoded" \
                               -d "grant_type=refresh_token&client_id=45e59eb93fb498140de733c44637d8df&refresh_token=''${REFRESH_TOKEN}")" || {
              echo "token request: network error" >&2
              return 1
          }

          if [[ "''${token_status}" == "400" || "''${token_status}" == "401" ]]; then
              local err
              err="$(jq -r '.error // "unknown"' < "''${token_body}" 2>/dev/null || echo unknown)"
              echo "token request: HTTP ''${token_status} (''${err}) — refresh token likely expired, see packages/default.nix for renewal" >&2
              return 2
          fi

          if [[ "''${token_status}" != "200" ]]; then
              echo "token request: HTTP ''${token_status}" >&2
              return 1
          fi

          access_token="$(jq -r .access_token < "''${token_body}")"
          if [[ -z "''${access_token}" || "''${access_token}" == "null" ]]; then
              echo "token request: response had no access_token" >&2
              return 2
          fi

          features_status="$(curl -sS \
                                  -o "''${features_body}" \
                                  -w '%{http_code}' \
                                  -X GET \
                                  -H "Authorization: Bearer ''${access_token}" \
                                  --url "https://api.viessmann-climatesolutions.com/iot/v2/features/installations/''${INSTALLATION_ID}/gateways/''${GATEWAY_SERIAL}/devices/''${DEVICE_ID}/features")" || {
              echo "features request: network error" >&2
              return 1
          }

          if [[ "''${features_status}" != "200" ]]; then
              echo "features request: HTTP ''${features_status}" >&2
              # 401/403/404 won't fix themselves by retrying.
              case "''${features_status}" in
                  401|403|404) return 2 ;;
                  *) return 1 ;;
              esac
          fi

          local temp
          temp="$(jq -r '.data[] | select(.feature == "heating.sensors.temperature.outside") | .properties.value.value' < "''${features_body}")"
          if [[ -z "''${temp}" || "''${temp}" == "null" ]]; then
              echo "features response: outside temperature feature missing" >&2
              return 2
          fi
          printf '%s' "''${temp}"
      }

      TEMP=""
      REASON=""
      ERR_FILE="$(mktemp -t claude-code.viessmann-err.XXXXXX)"
      trap 'rm -f "''${ERR_FILE}"' EXIT
      c=0
      while :; do
          c=$((c + 1))
          : > "''${ERR_FILE}"
          TEMP_OUT="$(getOutsideTemperature 2>"''${ERR_FILE}")" && rc=0 || rc=$?
          if (( rc == 0 )); then
              TEMP="''${TEMP_OUT}"
              break
          fi
          REASON="$(< "''${ERR_FILE}")"
          if (( rc == 2 )); then
              break
          fi
          if (( c >= 10 )); then
              break
          fi
          sleep 3
      done

      if [[ -n "''${TEMP}" ]]; then
        notifySendHome "$(printf "Aktuelle Temperatur: %.01f °C" "''${TEMP}")"
      else
        notifySendHome "Aktuelle Temperatur konnte nicht ermittelt werden (Versuche: $c): ''${REASON:-unbekannter Fehler}"
      fi
    '';
  };

  emacs-ediff-dispatch = writeShellApplication {
    name = "ediff-dispatch";
    runtimeInputs = [ ];
    inheritPath = true;
    bashOptions = [ "errexit" ];
    text = ''
      GIVEN_ARGS="$*"

      MODE="$1"

      shift

      if [[ "$MODE" == "merge" ]]; then
        emacsclient -c -e "(ediff-merge-files-with-ancestor \"$1\" \"$2\" \"$3\" nil \"$4\")"
      elif [[ "$MODE" == "diff-file" ]]; then
        if [[ -z $3 ]]; then
          emacsclient -c -e "(ediff-files \"$1\" \"$2\")"
        else
          emacsclient -c -e "(ediff-files3 \"$1\" \"$2\" \"$3\")"
        fi
      elif [[ "$MODE" == "diff-dir" ]]; then
        emacsclient -c -e "(ediff-directories \"$1\" \"$2\" \".*\")"
      else
        echo "Invalid arguments: '$GIVEN_ARGS'"
        exit 1
      fi
    '';
  };

  flameshotOcr = writeShellApplication {
    name = "flameshotOcr";

    runtimeInputs = [
      flameshot
      tesseract
      gxmessage
    ];

    text = ''
      bash -c 'flameshot gui -s -r |
        convert - -colorspace Gray -scale 1191x2000 -unsharp 6.8x2.69+0 -resize 500% png:- |
        tesseract - - |
        gxmessage -title "Decoded Data" -fn "Consolas 12" -wrap -geometry 640x480 -file -'
    '';
  };

  ripgrepFzf = writeShellApplication {
    name = "rgf";
    runtimeInputs = [
      bat
      fzf
    ];
    text = ''
      RELOAD='reload:rg --column --color=always --smart-case {q} || :'

      fzf < /dev/null \
          --disabled --ansi \
          --bind "start:$RELOAD" --bind "change:$RELOAD" \
          --bind 'enter:become:emacsclient -n -c +{2} {1}' \
          --bind 'ctrl-o:execute:emacsclient -n -c +{2} {1}' \
          --delimiter : \
          --preview 'bat --style=full --color=always --highlight-line {2} {1}' \
          --preview-window '~4,+{2}+4/3,<80(up)'
    '';
  };

  recordMeeting = writeShellApplication {
    name = "record-meeting";
    runtimeInputs = [
      pulseaudioFull
      ffmpeg
      coreutils
      libnotify
    ];
    inheritPath = false;
    bashOptions = [ "errexit" ];
    text = ''
      notify() { notify-send "$@" || true; }

      OUTPUT_DIR="."
      LABEL="''${1:+_''${1// /-}}"
      FILENAME="$OUTPUT_DIR/meeting_$(date +%Y%m%d_%H%M)''${LABEL}.mp3"

      # The defaults as of now: the streams stay on these nodes even if the
      # default changes mid-recording.
      SPK="$(pactl get-default-sink).monitor"
      MIC="$(pactl get-default-source)"

      echo "Recording both sides:"
      echo "  Mic:     $MIC"
      echo "  Speaker: $SPK"
      echo "  Output:  $FILENAME"
      echo "  Press Ctrl+C to stop"
      echo
      notify "record-meeting" "Recording to $FILENAME"

      # ffmpeg exits 255 on Ctrl+C, so its status cannot tell a requested stop
      # from a failure; the trap can. It also keeps bash alive past the signal.
      interrupted=0
      trap 'interrupted=1' INT
      rc=0
      ffmpeg -hide_banner -loglevel error -stats \
             -f pulse -i "$SPK" \
             -f pulse -i "$MIC" \
             -filter_complex amix=inputs=2:duration=longest \
             -ac 1 -ar 24000 -b:a 64k "$FILENAME" || rc=$?
      trap - INT
      echo

      if [[ -s "$FILENAME" ]]; then
        secs="$(ffprobe -v error -show_entries format=duration -of csv=p=0 "$FILENAME" | cut -d. -f1)"
        echo "Saved: $FILENAME ($(( ''${secs:-0} / 60 ))m$(( ''${secs:-0} % 60 ))s)"
      else
        echo "Nothing recorded: $FILENAME" >&2
      fi

      if (( rc != 0 && ! interrupted )); then
        echo "ERROR: ffmpeg stopped on its own (exit $rc)" >&2
        notify -u critical "record-meeting" "Recording stopped unexpectedly (ffmpeg exit $rc): $FILENAME"
        exit "$rc"
      fi
    '';
  };

  mpv-watch-later-overview = writers.writePython3Bin "mpv-watch-later-overview" { } (
    builtins.readFile ./mpv-watch-later-overview.py
  );

  claude-history = writers.writePython3Bin "claude-history" {
    libraries = [ python3Packages.colorama ];
  } (builtins.readFile ./claude-history.py);

  # Hourly by the session-digest user timer (../../home-manager/stuff); the suite is
  # checks.session-digest. git reads commit state, so it is pinned rather than taken from PATH.
  sessionDigest =
    writers.writePython3Bin "session-digest"
      {
        libraries = [ python3Packages.numpy ];
      }
      (
        builtins.replaceStrings [ ''"@git@"'' ] [ ''"${git}/bin/git"'' ] (
          builtins.readFile ./session-digest.py
        )
      );

  # Hourly on p1 by the calendar-today-<account> user timers (../../../p1/home.nix). gws is pinned
  # like git in session-digest: a user unit's PATH has neither.
  calendarToday = writers.writePython3Bin "calendar-today" { } (
    builtins.replaceStrings [ ''"@gws@"'' ] [ ''"${gws}/bin/gws"'' ] (builtins.readFile ./calendar-today.py)
  );

  # Hourly by the host-health user timer (../../home-manager/stuff); the suite is
  # checks.host-health.
  hostHealth = writers.writePython3Bin "host-health" { } (
    builtins.replaceStrings [ ''"@systemd@"'' ] [ ''"${systemd}/bin"'' ] (
      builtins.readFile ./host-health.py
    )
  );

  # Kagi search from the shell. Session link first (covered by the subscription), the paid
  # API as fallback; credentials from /run/agenix/kagi-{session,api-key} or env. Tests and
  # notes: ~/Stuff/2026-10/03-p1g8/kagi-search/. No shebang in the .py: the writer adds one.
  kagi-search = writers.writePython3Bin "kagi-search" {
    libraries = with python3Packages; [
      requests
      beautifulsoup4
      lxml
    ];
    flakeIgnore = [
      "E501"
      "W503"
      "W504"
    ];
  } (builtins.readFile ./kagi-search.py);

  gemini-vision = writeShellApplication {
    name = "gemini-vision";
    runtimeInputs = [
      coreutils
      curl
      jq
      pass
    ];
    text = builtins.readFile ./gemini-vision.sh;
  };

  chronic-file = writeShellApplication {
    name = "chronic-file";
    runtimeInputs = [ coreutils ];
    text = ''
      show_time=0
      if [[ "''${1:-}" == "--time" ]]; then
          show_time=1
          shift
      fi

      if [[ $# -eq 0 ]]; then
          echo "Usage: chronic-file [--time] <command> [args...]" >&2
          exit 1
      fi

      tmpfile=$(mktemp -t chronic-file.XXXXXX.log)

      start=$(date +%s%3N)

      exit_code=0
      "$@" >"$tmpfile" 2>&1 || exit_code=$?

      end=$(date +%s%3N)
      elapsed_ms=$(( end - start ))

      if (( elapsed_ms < 1000 )); then
          duration="''${elapsed_ms}ms"
      else
          duration="$(( elapsed_ms / 1000 )).$( printf '%03d' $(( elapsed_ms % 1000 )) | cut -c1-1 )s"
      fi

      if [[ $exit_code -eq 0 ]]; then
          rm -f "$tmpfile"
          if [[ $show_time -eq 1 ]]; then
              echo "OK (''${duration})" >&2
          fi
      else
          echo "FAILED (exit $exit_code, ''${duration}): $tmpfile" >&2
          exit $exit_code
      fi
    '';
  };

  rofiDownloadsPicker = writeShellApplication {
    name = "rofiDownloadsPicker";
    runtimeInputs = [
      coreutils
      findutils
      rofi
      xclip
      libnotify
      dragon-drop
      xdg-utils
    ];
    # pure = false: xdg-open dispatches to whatever handler the user
    # has installed, so it needs the session PATH, not just deps.
    inheritPath = true;
    bashOptions = [ "errexit" ];
    text = ''
      downloads="$HOME/Downloads"
      if [ ! -d "$downloads" ]; then
        notify-send "rofi-downloads" "no ~/Downloads"
        exit 1
      fi

      ret=0
      # Recurse into subdirs; %P yields paths relative to $downloads
      # (kept mtime-sorted, newest first) so "$downloads/$rel" holds.
      # -multi-select: Shift+Enter marks rows; rofi returns one per line.
      choice=$(find "$downloads" -type f -printf '%T@\t%P\n' 2>/dev/null \
        | sort -rn | cut -f2- \
        | rofi -dmenu -i -matching fuzzy -sort -sorting-method fzf -multi-select -p "downloads" \
            -kb-custom-1 "Alt+d" \
            -kb-custom-2 "Alt+o" \
            -mesg "Enter: copy  |  Alt+d: drag  |  Alt+o: open  |  Shift+Enter: mark") || ret=$?
      [ -z "$choice" ] && exit 0

      # One absolute path per selected line.
      mapfile -t rels <<< "$choice"
      full=()
      for rel in "''${rels[@]}"; do
        full+=("$downloads/$rel")
      done

      case "$ret" in
        10)
          xdragon --all --and-exit "''${full[@]}"
          ;;
        11)
          for f in "''${full[@]}"; do xdg-open "$f"; done
          ;;
        *)
          # Command substitution strips the trailing newline, so a single
          # selection copies clean and many copy newline-joined.
          clip=$(printf '%s\n' "''${full[@]}")
          printf '%s' "$clip" | xclip -i -selection clipboard
          notify-send "Copied path(s)" "$choice"
          ;;
      esac
    '';
  };

  # usage: rofiFilePicker [-L] [-d MAXDEPTH] ROOT PROMPT
  rofiFilePicker = writeShellApplication {
    name = "rofiFilePicker";
    runtimeInputs = [
      coreutils
      findutils
      rofi
      xclip
      libnotify
      dragon-drop
      xdg-utils
    ];
    # pure = false: xdg-open dispatches to whatever handler the user
    # has installed, so it needs the session PATH, not just deps.
    inheritPath = true;
    bashOptions = [ "errexit" ];
    text = ''
      opts=()
      depth=()
      while [ $# -gt 2 ]; do
        case "$1" in
          -L) opts=(-L); shift ;;
          -d) depth=(-maxdepth "$2"); shift 2 ;;
          *) echo "unknown option: $1" >&2; exit 2 ;;
        esac
      done
      root="$1"
      prompt="$2"
      if [ ! -d "$root" ]; then
        notify-send "rofi-$prompt" "no $root"
        exit 1
      fi

      ret=0
      # Pruned: dot-entries (undo-tree files, caches, .git, .stversions),
      # result symlinks into /nix/store (470k of ~/Stuff's 617k files under
      # -L), node_modules, and $root/Today (Stuff's link duplicating today's dir).
      # -printf reads mtime during the walk: 0.3s vs 8.5s for stat per file.
      # -multi-select: Shift+Enter marks rows; rofi returns one per line.
      choice=$(find "''${opts[@]}" "$root" "''${depth[@]}" \
            \( -name '.*' -o \( -name result -type l \) \
               -o -name node_modules -o -path "$root/Today" \) -prune \
            -o -type f -printf '%T@\t%P\n' 2>/dev/null \
        | sort -rn | cut -f2- \
        | rofi -dmenu -i -matching fuzzy -sort -sorting-method fzf -multi-select -p "$prompt" \
            -kb-custom-1 "Alt+d" \
            -kb-custom-2 "Alt+o" \
            -mesg "Enter: copy  |  Alt+d: drag  |  Alt+o: open  |  Shift+Enter: mark") || ret=$?
      [ -z "$choice" ] && exit 0

      mapfile -t rels <<< "$choice"
      full=()
      for rel in "''${rels[@]}"; do
        full+=("$root/$rel")
      done

      case "$ret" in
        10)
          xdragon --all --and-exit "''${full[@]}"
          ;;
        11)
          for f in "''${full[@]}"; do xdg-open "$f"; done
          ;;
        *)
          # Command substitution strips the trailing newline, so a single
          # selection copies clean and many copy newline-joined.
          clip=$(printf '%s\n' "''${full[@]}")
          printf '%s' "$clip" | xclip -i -selection clipboard >/dev/null 2>&1
          notify-send "Copied path(s)" "$choice"
          ;;
      esac
    '';
  };

  # ~/Stuff/Today is a symlink kept pointing at today's dated dir by
  # stuff-today (timer, cdt, Emacs); -L follows it and its contents.
  rofiStuffTodayPicker = writeShellApplication {
    name = "rofiStuffTodayPicker";
    text = ''exec ${rofiFilePicker}/bin/rofiFilePicker -L "$HOME/Stuff/Today" today'';
  };

  # Depth 4 = yyyy-mm/dd-host/topic/file: 5.2k rows vs 147k unlimited,
  # most of which are decompiled-APK trees below that.
  # The pull side of ../emacs/mh-annotate.el; /mh:notes runs it. emacsclient
  # comes from PATH: it has to be the one that matches the running Emacs.
  annotateTake = writeShellApplication {
    name = "annotate-take";
    runtimeInputs = [ coreutils ];
    text = builtins.readFile ./annotate-take.sh;
  };

  rofiStuffPicker = writeShellApplication {
    name = "rofiStuffPicker";
    text = ''exec ${rofiFilePicker}/bin/rofiFilePicker -d 4 "$HOME/Stuff" stuff'';
  };
}
