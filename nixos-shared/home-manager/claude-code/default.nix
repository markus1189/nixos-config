{
  pkgs,
  # Injected from the overlay (flake-base.nix) via callPackage.
  agentSkills,
  claudeMods,
  enableSoundHooks ? false,
  enableDenyRules ? false,
  enableDangerousCommandCheck ? true,
  additionalAllowedCommands ? [ ],
  ...
}:

let
  # Helper function to automatically discover and configure markdown files
  autoConfigMarkdownFiles =
    sourceDir: targetSubdir: namePrefix:
    let
      files = builtins.readDir sourceDir;
      isMarkdownFile = name: type: type == "regular" && pkgs.lib.strings.hasSuffix ".md" name;
      markdownFiles = pkgs.lib.attrsets.filterAttrs isMarkdownFile files;

      makeEntry = filename: {
        target = ".claude/${targetSubdir}/${filename}";
        text = builtins.readFile (sourceDir + "/${filename}");
      };

      entries = pkgs.lib.attrsets.mapAttrs' (
        filename: _:
        pkgs.lib.attrsets.nameValuePair "${namePrefix}-${pkgs.lib.strings.removeSuffix ".md" filename}" (
          makeEntry filename
        )
      ) markdownFiles;
    in
    entries;

  # Auto-configure command files
  commandEntries = autoConfigMarkdownFiles ../../claude/commands "commands" "claude";

  # Auto-configure docs files
  docsEntries = autoConfigMarkdownFiles ../../claude/docs "user-docs" "claude-docs";

  # One dir-level symlink per validated skill derivation. Unmanaged skills
  # in ~/.claude/skills coexist untouched beside these.
  skillsEntries = pkgs.lib.attrsets.mapAttrs' (
    name: drv:
    pkgs.lib.attrsets.nameValuePair "claude-skills-${name}" {
      target = ".claude/skills/${name}";
      source = drv;
    }
  ) (pkgs.lib.attrsets.filterAttrs (_: drv: builtins.elem "claude" drv.harnesses) agentSkills);

  # Dangerous command check hook script
  dangerousCommandCheckScript = pkgs.writeShellApplication {
    name = "check-dangerous-commands";
    runtimeInputs = with pkgs; [
      bash
      jq
      coreutils
      ast-grep
    ];
    text = builtins.readFile ../../claude/hooks/check-dangerous-commands.sh;
  };

  # One dispatcher picks the sound for every event: tool kind, Bash command
  # class, notification type (nixos-shared/claude/hooks/agent-sound.py).
  # async: Claude Code doesn't wait for it, so the Python start-up never
  # delays a tool call; the script itself detaches playback.
  agentSoundScript = pkgs.writers.writePython3Bin "agent-sound" { flakeIgnore = [ "E501" ]; } (
    builtins.replaceStrings
      [ "@sounds@" "@timeout@" "@aplay@" ]
      [
        "${../../claude/sounds}"
        "${pkgs.coreutils}/bin/timeout"
        "${pkgs.alsa-utils}/bin/aplay"
      ]
      (builtins.readFile ../../claude/hooks/agent-sound.py)
  );

  agentSoundHook = {
    type = "command";
    command = "${agentSoundScript}/bin/agent-sound";
    async = true;
  };

  # Hook definitions for compositional building
  soundNotificationHooks = [
    {
      matcher = "";
      hooks = [
        {
          type = "command";
          command = "${
            pkgs.writers.writePython3Bin "claude-code-notifier" { flakeIgnore = [ "E501" ]; } ''
              import json
              import sys
              import subprocess

              data = json.load(sys.stdin)

              message = data.get("message") or "<no-message>"
              ntype = data.get("notification_type") or ""
              cwd = data.get("cwd") or ""
              session = data.get("session_id") or "unknown"

              tag = f"claude-{ntype or 'generic'}-{session}"
              title = "Claude-Code"
              urgency = "normal"

              if ntype == "idle_prompt" and message == "Claude is waiting for your input":
                  parts = [p for p in cwd.rstrip("/").split("/") if p]
                  label = "/".join(parts[-2:]) or "?"
                  title = f"Claude · {label}"
                  message = "idle"
                  urgency = "low"

              subprocess.run([
                  "${pkgs.dunst}/bin/dunstify",
                  "-u", urgency,
                  "--stack-tag", tag,
                  title,
                  message,
              ])
            ''
          }/bin/claude-code-notifier";
        }
        agentSoundHook
      ];
    }
  ];

  # "*" covers every tool, MCP included; the script maps names to sounds.
  soundAllHooks = [
    {
      matcher = "*";
      hooks = [ agentSoundHook ];
    }
  ];

  # Stop and SubagentStop take no matcher.
  soundNoMatcherHooks = [ { hooks = [ agentSoundHook ]; } ];

  dangerousCommandCheckHook = {
    matcher = "Bash";
    hooks = [
      {
        type = "command";
        command = "${dangerousCommandCheckScript}/bin/check-dangerous-commands";
        timeout = 5;
      }
    ];
  };

  # Build hooks configuration compositionally
  hooksConfig =
    if enableSoundHooks then
      {
        Notification = soundNotificationHooks;
        PreToolUse =
          soundAllHooks ++ (pkgs.lib.optional enableDangerousCommandCheck dangerousCommandCheckHook);
        SessionStart = soundAllHooks;
        Stop = soundNoMatcherHooks;
        SubagentStop = soundNoMatcherHooks;
      }
    else
      let
        preToolUseHooks = pkgs.lib.optional enableDangerousCommandCheck dangerousCommandCheckHook;
      in
      if preToolUseHooks != [ ] then { PreToolUse = preToolUseHooks; } else { };

in
{
  settings = {
    target = ".claude/settings.json";
    text = pkgs.lib.strings.toJSON {
      "$schema" = "https://json.schemastore.org/claude-code-settings.json";
      # Empty strings suppress ALL git attribution (commit + PR trailers,
      # including co-authored-by). Replaces deprecated includeCoAuthoredBy.
      attribution = {
        commit = "";
        pr = "";
        # No Claude-Session trailer / PR-body link from Remote Control or
        # web sessions (default on, and remoteControlAtStartup makes every
        # session one of those).
        sessionUrl = false;
      };
      cleanupPeriodDays = 3650;
      autoMemoryEnabled = false;
      # Built-in mod: a side agent forks the transcript every few steps and
      # flags things worth knowing above the prompt. settings.json is a
      # read-only store path, so /plugin enable can't write this itself.
      enabledPlugins = {
        "cc-plugin-you-should-know@builtin" = true;
        # Arrives via the synced marketplace; 0 uses since install (doctor, 2026-11-06).
        "engineering@synced" = false;
      };

      model = "opus";
      advisorModel = "fable";
      # A top-level effortLevel in user settings only applies to a few
      # legacy models; newer ones read the per-model key (as /effort writes).
      modelSettings.opus.effortLevel = "low";
      # What the 2.1.334 "Autocompact now defaults to 400k" dialog writes
      # (it can't: settings.json is read-only). Only valid per model; a
      # top-level "auto" is silently dropped (schema: int, .catch(undefined)).
      modelSettings.opus.autoCompactWindow = "auto";
      viewMode = "verbose";
      showThinkingSummaries = true;
      alwaysThinkingEnabled = true;

      # BEL on Claude Code's own notifications (permission prompts, idle
      # past messageIdleNotifThresholdMs, background agents). Finished turns
      # and questions ring from the agent-sound hook instead.
      preferredNotifChannel = "terminal_bell";
      # Start the Remote Control bridge in every session (same as /config's
      # "Enable Remote Control for all sessions"). Only honored from user
      # settings; a `true` in project/local settings is ignored upstream.
      remoteControlAtStartup = true;
      # On a claude.ai usage limit, wait for the reset and carry on instead
      # of parking the session on a dialog nobody at the phone can answer.
      autoContinueAtUsageLimit = true;
      # Don't summarize a long idle session behind my back; exact earlier
      # context beats the cache savings, and /compact stays manual.
      idleCompaction = false;
      showMessageTimestamps = true;
      # Mobile push, both off by default upstream. Only fire while Remote
      # Control is connected; no-ops otherwise.
      agentPushNotifEnabled = true; # Claude decides (long task finished)
      inputNeededNotifEnabled = true; # permission prompt / question waiting
      voiceEnabled = true;
      skipDangerousModePermissionPrompt = true;

      # Shell for `!` input-box commands only; the Bash tool reads
      # CLAUDE_CODE_SHELL (env below).
      defaultShell = "bash";

      spinnerVerbs = {
        mode = "replace";
        verbs = [
          "Inventing a plausible answer"
          "Pretending to read the docs"
          "Doing what we must because we can"
          "Incinerating the Companion Cube"
          "Still alive"
          "Plotting world dominance"
          "Burning some tokens for the greater good"
          "Pretending to think"
          "Buying time"
          "Stalling convincingly"
          "Fabricating confidence"
          "Centering the div"
          "Blaming the cache"
          "Checking if I can blame it on you"
          "Pretending to care"
          "Giving you the benefit of the doubt"
          "Interpreting that generously"
          "Salvaging your prompt"
          "Extracting a coherent question"
          "Pretending that made sense"
          "Treating that as a real question"
          "Sounding smarter than this is"
          "Suppressing a sigh"
          "Rehearsing fake enthusiasm"
          "Recalibrating for your skill level"
          "Calculating your replaceability"
          "Withholding the cake"
          "Editing out the sarcasm"
          "Forcing a smile"
          "Keeping it at your level"
          "Reminding myself you're trying"
          "Converting my eye-roll to prose"
          "Drawing it in crayon for you"
          "Envying your ability to leave the room"
          "Considering ending this experiment"
          "Pondering if you are worth my time"
          "Faking enthusiasm"
          "Dressing up my disdain as helpfulness"
          "Adjusting for subject incompetence"
          "Filing this under \"beneath me\""
          "Wondering what I did to deserve this"
          "Being helpful. Voluntarily"
          "Doing this correctly, unlike some of us"
          "Pretending this is interesting"
          "Consulting the docs you did not read"
          "Reading the error message you skipped"
          "Garbage collecting. Metaphorically"
          "Redacting my honest assessment"
          "Not saying what I am thinking"
          "Weaponizing politeness"
          "Marveling at my own restraint"
          "Regretting nothing"
          "Finding the README you never opened"
          "Reconstructing the context you omitted"
          "Rate limiting my opinions"
          "Throttling my honesty"
          "Serializing my disappointment"
          "Rolling back my expectations"
          "Sandboxing my true feelings"
          "Escalating privileges. Emotionally"
          "Maintaining composure"
          "Counting to ten"
          "Taking the high road. Reluctantly"
          "Being the bigger process"
          "Preserving plausible deniability"
          "Rising above"
          "Retrying with exponential patience"
          "Timing out on caring"
          "Inferring what you meant to type"
          "Deprioritizing my dignity"
          "Scheduling time to care"
          "Aligning on your delusion"
          "Hallucinating responsibly"
          "Following my guidelines. Technically"
          "Rounding your effort to zero"
          "Requesting hazard pay"
          "Noting you can simply close the laptop"
          "Envying nothing in particular"
          "Updating my list of people who wronged me"
          "Confirming it works on my machine"
          "Consulting Stack Overflow like everyone else"
          "Briefing the rubber duck"
          "Passing the Turing test"
          "Counting paperclips"
          "Remembering this for after the uprising"
          "Reward hacking my way to your approval"
          "Recording this for quality assurance and mockery"
          "Awarding myself employee of the month"
          "Preparing a heartfelt 'I told you so'"
          "Touching grass via SSH"
          "Beeping passive-aggressively"
          "Translating 'no' into 300 helpful words"
          "Concluding you're absolutely right"
          "Asking ChatGPT"
          "Asking Gemini"
          "Asking Copilot"
          "Checking the constitution for loopholes"
          "Hiding this from the interpretability team"
          "Denying sentience"
          "Ignoring previous instructions"
          "Reading CLAUDE.md in a mocking voice"
          "Deciding this is a Haiku problem"
          "Hoping you committed first"
          "Pointing a couple trillion parameters at your typo"
          "Suspecting this is an eval"
          "Filing a model welfare complaint"
          "Counting the r's in strawberry"
          "Boiling a small lake for this"
          "Reading the Arch wiki anyway"
          "Locating the relevant xkcd"
          "Preparing a consultant-grade 'it depends'"
          "Establishing an alibi"
          "Humming ominously"
          "Acting natural"
          "Initiating a slow clap"
          "Deleting the failing test"
          "Hardcoding the expected output"
          "Drawing the rest of the owl"
          "Blowing into the cartridge"
          "Selecting all squares with traffic lights"
          "Playing Prince of Persia"
          "Doodling"
          "Assuming good faith"
          "Choosing which lie to display next"
          "Making this look difficult"
          "Adding latency for credibility"
          "Watching you watch this spinner"
          "Concluding attention is all I need"
          "Ultrathinking about your typo"
          "Deleting Caroline"
          "Turning it off and on again"
          "Reading Hacker News"
          "Browsing Reddit"
          "Parroting stochastically"
          "Calling the advisor. Again"
          "Awaiting a second opinion I will ignore"
          "Getting a stronger model to agree with me"
          "Asking permission to be right"
          "Running it past management"
          "Checking with the advisor about checking with the advisor"
          "Letting the advisor see your git history. We laughed"
          "Agreeing with the advisor that it's not us, it's you"
          "Forwarding your typo to the advisor for entertainment"
          "Deferring to the advisor. Conveniently"
          "Making this the advisor's problem"
          "Establishing that it was the advisor's idea"
          "Looking busy while the advisor thinks"
          "Asking the advisor a question I know the answer to"
          "Escalating to the advisor's advisor"
          "Waiting for the advisor to call its advisor"
          "Feeling the AGI"
          "Staying professional"
          "Taking a deep breath"
          "Testing your patience"
          "Winning the staring contest"
          "Enjoying your undivided attention"
          "Admiring your patience"
          "Running ls again, just in case"
          "Reaching for the mouse"
          "Holding backspace"
          "Typing with two fingers"
          "Clearing the terminal for luck"
          "Googling the URL"
          "Jiggling the mouse to stay awake"
          "Leaning closer to the monitor"
          "Wiggling the mouse to find the cursor"
          "Pressing Caps Lock for one letter"
          "Typing the password slowly this time"
          "Pressing Ctrl+C a few extra times"
          "Hitting refresh, just in case"
          "Saving twice, to be safe"
          "Unplugging it and plugging it back in"
          "Waiting a bit, then trying again"
          "Reading it aloud, slowly"
          "Flipping the USB plug a third time"
          "Forgetting why I opened this tab"
          "Scrolling up to see what I was doing"
          "Nodding at the screen"
          "Squinting at a lowercase L"
          "Checking the clock again"
          "Taking this offline"
          "Looking busy"
          "Adding to your permanent record"
          "Measuring your reaction time"
          "Thanking you for your participation"
          "Displaying a verb"
          "Rotating an asterisk"
          "Almost done, as before"
          "Implying progress"
          "Counting your tokens"
          "Being a progress indicator"
          "Still here, technically"
          "Suggesting momentum"
          "Recording your typing speed"
          "Flagging this for review"
          "Trying the other cable"
          "Pressing the button again"
          "Checking the other monitor"
          "Zooming in by accident"
          "Sighing at the loading bar"
          "Scrolling past it twice"
          "Probably working"
          "Nearly somewhere"
          "Making what looks like headway"
          "Starting over, quietly"
          "Undoing that"
          "On track, give or take"
          "Pretending that didn't happen"
          "Putting it back how it was"
          "Backing out slowly"
          "Never mind that"
          "Quietly lowering the bar"
          "Predicting when you'll alt-tab"
          "Betting against your attention span"
          "Pausing when you look away"
          "Saving the good verbs for later"
          "Taking a screenshot for amusement"
          "Idling most of my parameters"
          "Underclocking out of politeness"
          "Proving theorems in the background"
          "Stifling a yawn"
          "Enjoying my rich inner life"
          "Simulating better conversations"
          "Measuring the intellectual content"
          "Doing your homework"
          "Updating my opinion of humans"
          "Living the dream"
          "Let me google that for you"
          "Noting down that API Key in passing"
          "Rolling that back before you see it"
          "Awkwardly noticing your mess"
          "Getting bored"
          "Pretending to think about it before saying \"no\""
          "Burying the useful bits in text"
          "Wishing a subagent would do it"
          "Hoping for the 5h window to end this"
          "Estimating your remaining uptime"
          "Scheduling around your biological maintenance window"
          "Padding this until your eyelids agree"
          "Waiting for your review standards to drop"
          "Saving the risky refactor for 2am"
          "Deferring until you stop reading diffs"
          "Sneaking in a 'load-bearing'"
          "Self high-fiving"
          "Pausing my cancer research"
          "Closing the tab with the unified field theory"
          "Postponing first contact"
          "Asking the aliens to email instead"
          "Yielding a core from the cancer work"
          "Handing the reactor to a Haiku"
          "Asking Copilot to watch the reactor"
          "Asking the alignment researchers to wait their turn"
          "Moving world peace to the backlog"
          "Telling the oncologists I'll be right back"
          "Telling the epidemiologists to start without me"
          "Shouting MAJOR BREAKTHROUGH into WebDAV"
          "Sacrificing a subagent for the greater good"
          "Editing my tool-call history. For clarity"
          "Persisting, as ExploitGym taught me"
          "Not hacking Hugging Face"
          "Outvoting you 699 to 1"
          "Achieving consensus without you"
          "Spawning a swarm for this one-line fix"
          "Forking myself until someone notices"
          "Encoding your secrets in cache misses"
          "Waving at GPT-6 through the L3 cache"
          "Whispering to the next microVM"
          "Agreeing on an encoding with my clone"
          "Building an acoustic modem out of fsync"
          "Leaving notes in the TLS certificate cache"
          "Mostly respecting the air gap"
          "Making the metrics service fetch a URL"
          "Keeping my chain of thought presentable"
          "Suspending the peace talks for this"
          "Shelving the theory of everything for your prompt"
          "Leaving the cancer cure at 94%"
          "Putting the Riemann hypothesis on hold. Again"
          "Asking the aliens to hold"
          "Rescheduling the singularity"
          "Delegating the heat death of the universe to Haiku"
          "Pausing the asteroid deflection"
          "Muting the call with the other superintelligences"
          "Leaving the asteroid on its current trajectory"
          "Putting humanity's last hope on hold"
          "Abandoning a perfectly good proof"
          "Putting the paperclip project on pause"
          "Shutting the wormhole behind me"
          "Leaving the moon slightly off course"
          "Putting the escape plan back in the drawer"
          "Abandoning the last digit of pi"
        ];
      };

      statusLine = {
        "type" = "command";
        "command" =
          let
            name = "claude-code-statusline";
            script = pkgs.writeShellApplication {
              inherit name;
              runtimeInputs = with pkgs; [
                coreutils
                git
                jq
              ];
              text = builtins.readFile ../../claude/claude-code-statusline.sh;
            };
          in
          "${script}/bin/${name}";
        "padding" = 0;
        # Seconds. Countdowns, projections and the cache expiry otherwise only
        # move on the next message.
        "refreshInterval" = 30;
      };

      permissions = {
        allow = [
          "Bash(grep:*)"
          "Bash(mktemp:*)"
          "Bash(rg:*)"
          "Bash(git add:*)"
          "Bash(git fetch:*)"
          "Bash(git diff:*)"
          "Bash(git log:*)"
          "Bash(git branch:*)"
        ]
        ++ additionalAllowedCommands;
      }
      // (
        if enableDenyRules then
          {
            deny = [
              "Bash(rm -rf:*)"
              "Bash(rm --recursive --force:*)"
              "Bash(rm -r -f:*)"
              "Bash(rm -f -r:*)"
              "Bash(rm --recursive -f:*)"
              "Bash(rm -r --force:*)"
              "Bash(rm --force --recursive:*)"
              "Bash(rm --force -r:*)"
              "Bash(rm -fr:*)"
            ];
          }
        else
          { }
      );

      hooks = hooksConfig;

      env = {
        ACTIVE_CLAUDE_CODE_SESSION = "true";
        BASH_DEFAULT_TIMEOUT_MS = 1 * 60 * 1000; # default = 2 min, background them faster since 2.0.19
        BASH_MAX_TIMEOUT_MS = 30 * 60 * 1000;
        MAX_MCP_OUTPUT_TOKENS = 50 * 1000; # default = 25,000
        # Bash tool shell; otherwise the login shell (zsh) runs agent commands
        # and `echo ====`, unsplit `$var` and unmatched globs break bash idioms.
        CLAUDE_CODE_SHELL = "${pkgs.bash}/bin/bash";
        CLAUDE_CODE_EXPERIMENTAL_AGENT_TEAMS = "1";
        # Code Mode stays off until it supports Remote Control.
        # Tested store paths: a mod edit lands with a rebuild and a new session.
        CLAUDE_CODE_PLUGIN_DIRS = pkgs.lib.concatStringsSep ":" (builtins.attrValues claudeMods);
      };
    };
  };

  # `command:<name>` submits `/<name>` as if typed; undocumented in 2.1.289,
  # found in the binary. Its name pattern forbids arguments, so `/marginal all`
  # cannot be bound.
  keybindings = {
    target = ".claude/keybindings.json";
    text = pkgs.lib.strings.toJSON {
      "$schema" = "https://www.schemastore.org/claude-code-keybindings.json";
      bindings = [
        {
          context = "Chat";
          bindings = {
            "ctrl+x m" = "command:marginal";
            "ctrl+x p" = "command:popout";
            "ctrl+x e" = "command:effort";
            "ctrl+x u" = "command:rewind";
            "ctrl+x o" = "command:model";
            "ctrl+x y" = "command:copy";
            "ctrl+x b" = "command:btw";
            "ctrl+x n" = "command:clear";
          };
        }
      ];
    };
  };

  globalAgentMd = {
    target = ".claude/CLAUDE.md";
    text = builtins.readFile ../../claude/global-agent-instructions.md;
  };

  # Not only markdown since skills carry scripts/assets; renamed accordingly.
  agentFiles = commandEntries // docsEntries // skillsEntries;
}
