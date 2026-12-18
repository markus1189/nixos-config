{
  config,
  pkgs,
  osConfig,
  inputs,
  ...
}:

let
  # Absolute, not "$HOME/...": systemd units neither expand $HOME nor source
  # hm-session-vars.sh, so outside a shell pass falls back to ~/.password-store.
  passDir = "${config.home.homeDirectory}/.local/share/password-store";
in
{
  imports = [
    ./atuin-sync.nix
    ../nixos-shared/home-manager/stuff/default.nix
    # Sets programs.git and installs the global gitleaks config (xdg.configFile).
    ../nixos-shared/home-manager/git/default.nix
    ../nixos-shared/home-manager/dunst/default.nix
    ../nixos-shared/home-manager/emacs-links/default.nix
    ../nixos-shared/home-manager/firefox/default.nix
    ../nixos-shared/home-manager/imv/default.nix
    ../nixos-shared/home-manager/mouse-jiggle/default.nix
    ../nixos-shared/home-manager/rumdl/default.nix
    ../nixos-shared/home-manager/starship/default.nix
    ../nixos-shared/home-manager/vim/default.nix
    ../nixos-shared/home-manager/zsh/default.nix
    ../nixos-shared/home-manager/xmonad-autostart/default.nix
    ../nixos-shared/home-manager/mail/default.nix
  ];

  home = {
    stateVersion = "18.09";

    packages = with pkgs; [
      source-code-pro
      dunst
      myScripts.mpv-watch-later-overview
      myScripts.claude-history
      myScripts.kagi-search
      myScripts.addToRaindropScript
      myScripts.annotateTake
    ];

    file =
      let
        claudeConfig = pkgs.callPackage ../nixos-shared/home-manager/claude-code {
          enableSoundHooks = true;
          enableDenyRules = true;
          additionalAllowedCommands = [
            "Bash(git commit:*)"
            "Bash(git show:*)"
          ];
        };
        opencodeConfig = pkgs.callPackage ../nixos-shared/home-manager/opencode { };
        piAgentConfig = pkgs.callPackage ../nixos-shared/home-manager/pi-agent {
          globalAgentMdText = claudeConfig.globalAgentMd.text;
        };
        requestyPrices = pkgs.callPackage ../nixos-shared/requesty-prices { };
        withRequestyMeta =
          id: model:
          let
            c = requestyPrices.costOf id;
          in
          model
          // {
            limit = requestyPrices.limitOf id;
            cost = {
              inherit (c) input output;
              cache = {
                read = c.cacheRead;
                write = c.cacheWrite;
              };
            };
          };
      in
      {
        "claude-code" = claudeConfig.settings;
        "claude-md" = claudeConfig.globalAgentMd;
        # Laptops only: its one binding opens the marginal mod, which nuc lacks.
        "claude-keybindings" = claudeConfig.keybindings;

        "gemini-global" = {
          target = ".gemini/GEMINI.md";
          inherit (claudeConfig.globalAgentMd) text;
        };

        "copilot-instructions-global" = {
          target = ".copilot/copilot-instructions.md";
          inherit (claudeConfig.globalAgentMd) text;
        };

        "opencode-config" = {
          target = ".config/opencode/opencode.json";
          text = pkgs.lib.strings.toJSON {
            "$schema" = "https://opencode.ai/config.json";

            # Nix owns the binary; the self-updater would only nag.
            update = "disable";

            providers = {
              # Not "requesty": that id merges in models.dev's built-in Requesty
              # catalog (171 models, mostly off our access list), and v2 dropped the
              # per-provider whitelist that could hide them.
              "requesty-cc" = {
                name = "Requesty Codecentric";
                package = "aisdk:@ai-sdk/openai-compatible";
                settings = {
                  baseURL = "https://router.eu.requesty.ai/v1";
                  apiKey = "{env:REQUESTY_API_KEY_CC}";
                };

                # Not models.dev-backed (see above), so opencode knows no prices or
                # context limits.
                models = pkgs.lib.mapAttrs withRequestyMeta {
                  "vertex/gemini-3.8-flash@eu" = {
                    name = "Gemini 3.8 Flash";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "azure/gpt-6.3-astra@swedencentral" = {
                    name = "GPT 6.3 Astra";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "azure/gpt-6.2-sol@swedencentral" = {
                    name = "GPT 6.2 Sol";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "azure/gpt-6.1-terra@swedencentral" = {
                    name = "GPT 6.1 Terra";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "azure/gpt-6-luna@swedencentral" = {
                    name = "GPT 6 Luna";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "vertex/gemini-4-argon@eu" = {
                    name = "Gemini 4 Argon";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "vertex/gemini-4-carbon@eu" = {
                    name = "Gemini 4 Carbon";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "vertex/gemini-4-hydrogen@eu" = {
                    name = "Gemini 4 Hydrogen";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "vertex/gemini-4-neon@eu" = {
                    name = "Gemini 4 Neon";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "vertex/gemini-3.5-flash-lite@eu" = {
                    name = "Gemini 3.5 Flash Lite";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  # Routes and image input match pi's models.json.
                  "sference/glm-5.3" = {
                    name = "GLM 5.3";
                  };

                  "sference/glm-5.3-flash" = {
                    name = "GLM 5.3 Flash";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "melious/deepseek-v4.1-flash-1214" = {
                    name = "DeepSeek V4.1 Flash 1214";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "melious/kimi-k3.1-pro" = {
                    name = "Kimi K3.1 Pro";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "tensorx/minimax-m3" = {
                    name = "MiniMax M3";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "tensorx/minimax-m3.1-flash" = {
                    name = "MiniMax M3.1 Flash";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "tensorx/qwen3.8" = {
                    name = "Qwen 3.8";
                  };

                  "tensorx/qwen3.8-flash-next" = {
                    name = "Qwen 3.8 Flash Next";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "tensorx/qwen4-35b-a3b" = {
                    name = "Qwen 4 35B-A3B";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "mistral/mistral-5-flash" = {
                    name = "Mistral 5 Flash";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "mistral/mistral-5-nano" = {
                    name = "Mistral 5 Nano";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "mistral/glm-5-4" = {
                    name = "GLM 5.4";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  # No thinking block on Opus/Sonnet 5.5: they think adaptively when none
                  # is sent, and opencode's schema (type enum ["enabled","disabled"])
                  # can't express adaptive+effort. Requesty answered a legacy
                  # thinking.type="enabled" request with 200 for both on 2026-10-13, but
                  # whether it maps that onto adaptive is unverified.
                  "bedrock/claude-opus-5-5@eu-central-1" = {
                    name = "Claude Opus 5.5";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "vertex/claude-sonnet-5-5@eu" = {
                    name = "Claude Sonnet 5.5";
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };

                  "vertex/claude-haiku-5-5@eu" = {
                    name = "Claude Haiku 5.5";
                    settings.thinking = {
                      type = "enabled";
                      budgetTokens = 16000;
                    };
                    capabilities = {
                      input = [
                        "text"
                        "image"
                      ];
                      output = [ "text" ];
                    };
                  };
                };
              };
            };
          };
        };

        # opencode saves its UI settings here by replacing the symlink with a
        # file; force lets activation reset them instead of failing.
        "opencode-cli-config" = {
          target = ".config/opencode/cli.json";
          force = true;
          text = pkgs.lib.strings.toJSON {
            "$schema" = "https://opencode.ai/v2/cli.json";
            scroll.speed = 5;
            # <leader>m is marginal's, as in Claude Code and pi.
            keybinds."model.list" = "<leader>o";
            attention = {
              enabled = true;
              notifications = true;
              sound = false;
            };
            theme = {
              name = "opencode";
              mode = "dark";
            };
            animations = true;
            diffs.wrap = "word";
            session = {
              grouping = "none";
              image_preview = true;
              markdown = "rendered";
              scrollbar = true;
              sidebar = "auto";
              thinking = "show";
              verbosity = "high";
            };
            prompt = {
              image_preview = false;
              paste = "compact";
            };
            tabs.mode = "off";
            terminal = {
              copy = "select";
              title = true;
            };
            debug.devtools = true;
          };
        };

        # The BEL has to come from the TUI process: server plugins run in
        # the background service, whose stdout is not the terminal.
        "opencode-plugin-terminal-bell" = {
          target = ".config/opencode/plugins/terminal-bell/tui.ts";
          text = builtins.readFile ../nixos-shared/home-manager/opencode/terminal-bell.ts;
        };

        "opencode-plugin-popout" = {
          target = ".config/opencode/plugins/popout/tui.ts";
          text = builtins.readFile ../nixos-shared/home-manager/opencode/popout.ts;
        };

        # The whole directory: tui.ts imports its siblings, resolved from the
        # store path opencode loads it by.
        "opencode-plugin-marginal" = {
          target = ".config/opencode/plugins/marginal";
          source = "${pkgs.marginal}/share/opencode/plugins/marginal";
        };

        "opencode-plugin-sounds" = {
          target = ".config/opencode/plugins/sounds.ts";
          source = pkgs.replaceVars ../nixos-shared/home-manager/opencode/sounds.ts {
            aplay = pkgs.alsa-utils;
            inherit (pkgs) coreutils dunst;
            sounds = "${../nixos-shared/claude/sounds}";
          };
        };

        "opencode-plugin-check-dangerous-commands" = {
          target = ".config/opencode/plugins/check-dangerous-commands.ts";
          source = opencodeConfig.checkDangerousCommandsPlugin;
        };

        "opencode-global-rules" = {
          target = ".config/opencode/AGENTS.md";
          inherit (claudeConfig.globalAgentMd) text;
        };

        "visidatarc" = {
          target = ".visidatarc";
          text = ''
            import json

            options.disp_date_fmt = '%Y-%m-%d %H:%M:%S.%f%z'
            options.disp_float_fmt = '{:.04f}'

            options.reddit_client_id = 'AM6u5feracoVWJ3gJWTnCA'
            options.reddit_client_secret = open('/run/agenix/reddit-visidata').read().strip()

            Sheet.bindkey(ALT + '.', 'repeat-input')
            Sheet.bindkey('z' + ALT + '.', 'repeat-last')

            def mh_utc_from_unix(seconds):
              return datetime.datetime.utcfromtimestamp(seconds).strftime('%Y-%m-%dT%H:%M:%SZ')

            def mh_fromjson(s):
              return json.loads(s)
          '';
        };

        "xmonad.hs" = {
          target = ".xmonad/xmonad.hs";
          source = pkgs.myConfigFiles.xmonad;
        };

        "flameshot-config" = {
          target = ".config/flameshot/flameshot.ini";
          text = ''
            [General]
            ; flameshot 14 asks which monitor to capture; take the one the
            ; cursor is on instead. X11 only -- ignored on Wayland.
            captureActiveMonitor=true
            copyPathAfterSave=true
            disabledTrayIcon=false
            drawColor=#ff0000
            drawThickness=3
            saveAfterCopy=true
            ; flameshot 14 defaults to xdg-desktop-portal capture; xmonad has no portal
            useX11LegacyScreenshot=true
            ; Today is a symlink managed by stuff-today, which creates screenshots/
            savePath=${config.home.homeDirectory}/Stuff/Today/screenshots
            uiColor=#ee8903

            [Shortcuts]
            TYPE_PIN=Ctrl+P
          '';
        };

        "edbrowse-config" = {
          target = ".ebrc";
          text = ''
            #  The cookie jar-where we store the http cookies.
            #jar=/home/mylogin/outside/cookies

            webtimer=60
            mailtimer=180

            agent=Lynx/2.8.4rel.1 libwww-FM/2.14
            agent=Mozilla/4.0(compatible;MSIE 7.0;Windows NT 6.1;WOW64;Trident/5.0;SLCC2; .NET CLR 2.0.50727; .NET CLR 3.5.30729; .NET CLR 3.0.30729;Media Center PC 6.0; .NET4.0C; .NET4.0E)

            function:init{
            # Display the size of each file in a directory listing
            ls=s

            # character limit when displaying a line
            ll 700
            # enable readline
            rl+
            }
          '';
        };

        "warpd-config" = {
          text = ''
            hint_activation_key: C-;
            cursor_color: #f3843d
            hint_bgcolor: #1e1e1e
            hint_fgcolor: #f3843d
            hint_border_radius: 4
            hint_font: Source Code Pro
            hint_size: 17
            hint2_size: 14
            hint2_gap_size: 2
            hint2_grid_size: 3
            hint2_chars: hjklasdfyuionm
            indicator: topright
            indicator_size: 20
            hint_chars: qwertz12345xcvbasdfhjklyuiop67890n/
            buttons: space , question
            oneshot_buttons: Return - /
          '';
          target = ".config/warpd/config";
        };

        "global-sbt-aliases" = {
          target = ".sbt/1.0/global-aliases.sbt";
          text = ''
            addCommandAlias("r", "reload")
            addCommandAlias("c", "Test/compile")
            addCommandAlias("t", "test")
            addCommandAlias("to", "testOnly")
            addCommandAlias("d", "set javaOptions += \"-agentlib:jdwp=transport=dt_socket,server=y,suspend=y,address=5005\"")
            addCommandAlias("do","set javaOptions -= \"-agentlib:jdwp=transport=dt_socket,server=y,suspend=y,address=5005\"")
          '';
        };

        "extrakto-conf" = {
          target = ".config/extrakto/extrakto.conf";
          text = ''
            # extrakto filter definitions

            # To override an existing filter just specify the new values.
            # For example, if you prefer to split words on comma as well you can define:
            # [word]
            # regex: ([^][(){}=$─-➿-, \t\n\r]+)

            # define a section per filter
            # each filter must have at least a regex containing one or more capture groups
            # regex:   a python regex expression
            # enabled: is filter active (default True)
            # in_all:  is included in --all (default True)
            # lstrip:  characters to strip from left result
            # rstrip:  characters to strip from right result
            # exclude: exclude result if matching
            # alt2-9:  alternate result (see url)

            [word]
            # "words" consist of anything but the following characters:
            # [](){}=$
            # unicode range 2500-27BF which includes:
            # - Box Drawing
            # - Block Elements
            # - Geometric Shapes
            # - Miscellaneous Symbols
            # - Dingbats
            # unicode range E000-F8FF (private use/Powerline)
            # and whitespace ( \t\n\r)
            # regex: [^][(){}=$\u2500-\u27BF\uE000-\uF8FF \t\n\r]+
            regex: ([^][(){}=$─-➿- \t\n\r]+)
            lstrip: ,:;()[]{}<>'"|
            rstrip: ,:;()[]{}<>'"|.
            in_all: False

            [path]
            # separator: (?=[ \t\n]|"|\(|\[|<|\')?
            # optionally starts with: (~|/)?
            regex: (?:[ \t\n\"([<':]|^)(~|/)?([-~a-zA-Z0-9_+-,.]+/[^ \t\n\r|:"'$%&)>\]]*)
            # exclude transfer speeds like 5k/s or m/s, and page 1/2
            exclude: [kmgKMG]/s$|^\d+/\d+$
            # remove invalid end characters (like punctuation or markdown syntax)
            rstrip: ",):"

            [url]
            regex: (https?://|git@|git://|ssh://|s*ftp://|file:///)([a-zA-Z0-9?=%/_.:,;~@!#$&()*+-]*)
            alt2: ://([^/? ]+)
            # remove invalid end characters (like punctuation or markdown syntax)
            rstrip: ",):"

            [quote]
            regex: ("[^"\n\r]+")
            alt2: "([^"\n\r]+)"

            [s-quote]
            regex: ('[^'\n\r]+')
            alt2: '([^'\n\r]+)'
          '';
        };

        "lnav-custom-formats" = {
          target = ".lnav/formats/custom/custom-formats-home-manager.json";
          text = pkgs.lib.strings.toJSON {
            "$schema" = "https://lnav.org/schemas/format-v1.schema.json";
            logback_log = {
              title = "Java Logback Format";
              description = "Log format for most logback formats";
              json = true;
              level-field = "level";
              level = {
                error = "ERROR";
                warning = "WARN";
                info = "INFO";
              };
              timestamp-field = "@timestamp";
              body-field = "message";
            };
          };
        };

        "dungeon crawl stone soup" = {
          target = ".crawlrc";
          text = ''
            travel_delay = -1
            show_travel_trail = true

            default_manual_training = true

            ai := autoinscribe
            ai += of identify:@r1
            ai += curing:@q1
          '';
        };

        "emacs-dired-desktop" = {
          target = ".local/share/applications/emacs-dired.desktop";
          text = ''
            [Desktop Entry]
            Name=Emacs (Dired)
            Exec=emacsclient -c %u
            Type=Application
            MimeType=inode/directory;
            NoDisplay=true
          '';
        };

      }
      // claudeConfig.agentFiles
      // opencodeConfig.markdownFiles
      // piAgentConfig.linkedFiles
      // {
        # pass's fallback when PASSWORD_STORE_DIR is unset (claude-remote-control
        # sessions); out-of-store so it stays the live, writable git repo.
        ".password-store".source = config.lib.file.mkOutOfStoreSymlink passDir;
      };
  };

  programs = {
    mr = {
      enable = true;
      settings =
        let
          clonedRepo = owner: repo: {
            "repos/clones/${repo}".checkout = "git clone 'https://github.com/${owner}/${repo}' '${repo}'";
          };
          projectRepo = repo: {
            "repos/projects/${repo}".checkout = "git clone 'git@github.com:markus1189/${repo}.git'";
          };
        in
        {
          "repos/nixos-config".checkout =
            "git clone 'git@github.com:markus1189/nixos-config.git' 'nixos-config'";
        }
        // clonedRepo "nixos" "nixpkgs"
        // clonedRepo "nix-community" "home-manager"
        // projectRepo "tiervermittlung-bot"
        // projectRepo "hocket"
        // projectRepo "marginal"
        // projectRepo "bookbuddy.koplugin"
        // projectRepo "ciqt"
        // projectRepo "tools";
    };

    zathura = {
      enable = true;
      options = {
        selection-clipboard = "clipboard";
      };
    };

    alacritty = # config documentation at https://alacritty.org/config-alacritty.html
      let
        emacsclient-jump = pkgs.writeShellScript "emacsclient-jump" ''
          # Parse argument: /path/to/file or /path/to/file:123
          input="$1"

          if [[ "$input" =~ ^(.+):([0-9]+)$ ]]; then
            # Contains line number
            filepath="''${BASH_REMATCH[1]}"
            linenum="''${BASH_REMATCH[2]}"
            exec ${pkgs.emacs}/bin/emacsclient -n "+''${linenum}" "''${filepath}"
          else
            # No line number
            exec ${pkgs.emacs}/bin/emacsclient -n "''${input}"
          fi
        '';
      in
      {
        enable = true;
        settings = {
          font.size = 9;
          window = {
            opacity = 0.92;
            blur = false;
          };
          selection.save_to_clipboard = true;
          mouse.hide_when_typing = true;
          keyboard.bindings = [
            {
              key = "v";
              mods = "Alt";
              action = "Paste";
            }
            {
              key = "F";
              mods = "Control|Shift";
              action = "None";
            }
          ];
          hints = {
            enabled = [
              # Default: URL/hyperlink hints (preserving Alacritty default)
              {
                command = "xdg-open";
                hyperlinks = true;
                post_processing = true;
                persist = false;
                mouse = {
                  enabled = false;
                };
                binding = {
                  key = "O";
                  mods = "Control|Shift";
                };
                regex = "(ipfs:|ipns:|magnet:|mailto:|gemini://|gopher://|https://|http://|news:|file:|git://|ssh:|ftp://)[^\\u0000-\\u001f\\u007f-\\u009f<>\"\\\\s{-}\\\\^⟨⟩`]+";
              }
              # File path hints - open with emacsclient (FF style, supports :line notation)
              {
                regex = "(~?/(?:\\\\\\\\.|\\\\S)+)(:[0-9]+)?";
                command = "${emacsclient-jump}";
                post_processing = true;
                mouse = {
                  enabled = false;
                  mods = "None";
                };
                binding = {
                  key = "F";
                  mods = "Control|Shift";
                };
              }
              # Git commit hash hints - copy to clipboard
              {
                regex = "[0-9a-f]{7,40}";
                action = "Select";
                mouse = {
                  enabled = false;
                  mods = "None";
                };
                binding = {
                  key = "C";
                  mods = "Control|Shift";
                };
              }
            ];
          };
        };
      };

    ghostty = {
      enable = true;
      enableZshIntegration = true;
      settings = {
        mouse-hide-while-typing = true;

        copy-on-select = "clipboard";

        app-notifications = "no-clipboard-copy";

        background-opacity = 0.95;
        background = "#0d0d0d";
        background-blur = false;
        gtk-titlebar = false;

        shell-integration-features = "no-cursor";

        confirm-close-surface = false;

        font-feature = "-calt, -liga, -dlig";

        bell-features = "no-title";

        keybind = [
          "alt+v=paste_from_clipboard"
          "ctrl+enter=unbind"
          "ctrl+shift+f=unbind"
          "ctrl+shift+o=unbind"
          "ctrl+shift+t=unbind"
          "ctrl+shift+p=unbind"
          "ctrl+shift+i=unbind"
        ];
      };
    };

    atuin = {
      enable = true;
      settings = {
        show_preview = true;
        max_preview_height = 5;
        history_filter = [ "DONOTTRACK" ];
        inline_height = 25;
        update_check = false;

        # Self-hosted sync via SSH tunnel to nuc. Tunnel + sync is driven
        # by the atuin-sync systemd user timer (see atuin-sync.nix).
        sync_address = "http://127.0.0.1:49888";
        auto_sync = false;
      };
    };

    bash.enable = true;

    direnv = {
      enable = true;
      enableBashIntegration = true;
      nix-direnv = {
        enable = true;
        package = pkgs.masterPkgs.nix-direnv;
      };
      enableZshIntegration = true;
    };

    delta = {
      enable = true;
      enableGitIntegration = true;
      options = {
        navigate = true;
        features = "side-by-side line-numbers decorations";
      };
    };

    jujutsu = {
      enable = true;
      settings = {
        user = {
          name = "Markus Hauck";
          email = "markus1189@gmail.com";
        };

        merge-tools = {
          ediff = {
            merge-args = [
              "merge"
              "$left"
              "$right"
              "$base"
              "$output"
            ];
            diff-args = [
              "diff-dir"
              "$left"
              "$right"
            ];
            edit-args = [
              "diff-dir"
              "$left"
              "$right"
            ];
            program = "${pkgs.myScripts.emacs-ediff-dispatch}/bin/ediff-dispatch";
          };
        };

        revsets = {
          log = "@ | ancestors(immutable_heads().., 5) | trunk()";
        };

        ui = {
          default-command = [ "log" ];
        };
      };
    };

    mpv = {
      enable = true;
      package = pkgs.mpv.override {
        scripts = with pkgs.mpvScripts; [
          # Its default g/G/h/H keys (segment submission and votes) outrank
          # mpv's builtin g-* prefix menus (g-h history, g-c chapters, ...),
          # and even a user input.conf g-h does not win. Drop the keys; the
          # named bindings stay reachable via script-binding sponsorblock/<name>.
          (sponsorblock.overrideAttrs (old: {
            postPatch = (old.postPatch or "") + ''
              sed -Ei 's/mp\.add_key_binding\("[gGhH]", /mp.add_key_binding(nil, /' sponsorblock.lua
            '';
          }))
          mpris
          smartskip
          mpv-notify-send
        ];
      };

      # Values are emitted in mpv's %<len>%<value> form, so spaces, quotes
      # and '#' need no quoting of their own here.
      config = {
        write-filename-in-watch-later-config = true;
        save-position-on-quit = true;
        # Enables the built-in g-h watch history menu (select.lua)
        save-watch-history = true;
        osd-msg3 = "\${time-pos} / \${duration} [\${playtime-remaining} @ \${speed}]";
        osd-duration = 5000;
        osd-font-size = 40;

        # Video output
        vo = "gpu-next";
        gpu-api = "vulkan";
        # Pin render to the Intel iGPU -- libplacebo otherwise defaults to the
        # discrete NVIDIA dGPU, which wakes it and forces an Intel->NVIDIA copy.
        # (p1 is Intel-only, so this name simply won't match there and is ignored.)
        vulkan-device = "Intel(R) Graphics (ARL)";
        hwdec = "vaapi,nvdec-copy";

        # Debanding
        deband = true;
        deband-iterations = 2;
        deband-threshold = 35;
        deband-range = 16;
        deband-grain = 5;

        volume-max = 300;

        # Any non-empty sub-langs stops ytdl_hook from adding `--sub-langs all`
        # (every machine-translated track). Keep in sync with yt-dlp.conf.
        ytdl-raw-options-append = "sub-langs=en.*,de-orig";
      };

      profiles.stream = {
        cache = true;
        demuxer-max-bytes = "1000MiB";
        demuxer-readahead-secs = 60;
        cache-secs = 600;
        prefetch-playlist = true;
      };

      bindings = {
        "!" =
          ''run sh -c "echo ''${path} >> list.txt && notify-send mpv \"Saved ''${path} to ''${working-directory}/list.txt\""'';
      };
    };

    password-store = {
      enable = true;
      package = pkgs.pass.withExtensions (exts: [ exts.pass-otp ]);
      settings = {
        PASSWORD_STORE_DIR = passDir;
      };
    };

    autorandr = {
      enable = true;
      # Profiles are per-host (different panels + connector enumeration):
      # p1/home.nix and p1g8/home.nix, merged in via
      # home-manager.users.*.imports in each configuration.nix.
      # stalonetray computes its corner once at start (laptop/laptop.nix
      # sessionCommands); restart it after every switch (Super+F1/F2).
      hooks.postswitch.restart-stalonetray = ''
        ${pkgs.procps}/bin/pkill -x stalonetray || true
        ${pkgs.util-linux}/bin/setsid -f ${pkgs.stalonetray}/bin/stalonetray --geometry "1x1+$(${pkgs.xrandr}/bin/xrandr | ${pkgs.gawk}/bin/awk '/ primary /{split($4,g,/[x+]/); print g[1]+g[3]-17 "+" g[2]+g[4]-17; exit}')" --grow-gravity E --icon-size 16 --slot-size 17 --window-type dock --window-strut bottom --skip-taskbar --sticky --transparent >/dev/null 2>&1
      '';
    };

    rofi = {
      enable = true;

      # Was a hand-written ~/.config/rofi/config.rasi: the packaged Arc-Dark
      # theme plus our accent overrides. mkLiteral keeps colour and variable
      # references unquoted, which rasi requires.
      theme =
        let
          inherit (config.lib.formats.rasi) mkLiteral;
        in
        {
          "@import" = "${pkgs.rofi}/share/rofi/themes/Arc-Dark.rasi";

          "*" = {
            accent = mkLiteral "#f3843d";
            accent-text = mkLiteral "#000000";
            selected-normal-background = mkLiteral "@accent";
            selected-normal-foreground = mkLiteral "@accent-text";
            selected-active-background = mkLiteral "@accent";
            selected-active-foreground = mkLiteral "@accent-text";
            selected-urgent-background = mkLiteral "#cc4444";
            selected-urgent-foreground = mkLiteral "#ffffff";
          };

          "element selected, element selected.active, element-text selected, element-text selected.active" = {
            background-color = mkLiteral "@accent";
            text-color = mkLiteral "@accent-text";
          };
        };
    };

    sioyek = {
      enable = true;
      bindings = {
        "next_page" = "J";
        "previous_page" = "K";
      };
    };

    fd = {
      enable = true;
    };
  };

  services = {
    picom = {
      enable = true;
      backend = "glx";
      vSync = true;
    };

    flameshot.enable = true;

    clipcat = {
      enable = true;
      # We have our own zsh clipboard widget (nixos-shared/zsh.nix) and the
      # integration would bind ^\ / ^] - leave it off to avoid a turf war.
      enableZshIntegration = false;

      daemonSettings = {
        daemonize = true; # overridden by the unit's --no-daemon; kept for module parity
        max_history = 9999; # was CM_MAX_CLIPS=9999
        # MUST stay false (and be set explicitly - clipcat defaults it true):
        # with sync on, clipcatd takes ownership of both PRIMARY and CLIPBOARD,
        # which breaks its own change-detection (BadAtom on GetProperty) and it
        # captures nothing. False = watch both independently, like clipmenu did.
        synchronize_selection_with_clipboard = false;

        watcher = {
          enable_clipboard = true;
          enable_primary = true;
          capture_image = true;
          # Skip clips tagged sensitive by password managers.
          sensitive_mime_types = [ "x-kde-passwordManagerHint" ];
          # Never store clips matching these regexes (tune to taste). Example:
          #   "^[0-9]{6,8}$"  -> bare OTP codes
          denied_text_regex_patterns = [ ];
        };

        # dunst already handles our toasts; clipcat notifying on every copy is noise.
        desktop_notification.enable = false;
      };

      menuSettings = {
        # Use the loopback TCP endpoint, not the default unix socket: the
        # socket can lag on first boot (daemon comes up TCP-only briefly),
        # which makes the keybinding silently fail. TCP is always up.
        server_endpoint = "http://127.0.0.1:45045";
        finder = "rofi";
        rofi = {
          menu_length = 30; # was CM_HISTLENGTH=30
          line_length = 100;
          menu_prompt = "Clipcat";
        };
      };

      # Keep clipcatctl on the same endpoint so CLI debugging Just Works.
      ctlSettings = {
        server_endpoint = "http://127.0.0.1:45045";
      };
    };

    gpg-agent = {
      enable = true;
      defaultCacheTtl = 60 * 60 * 9;
      maxCacheTtl = 60 * (14 * 60 + 45);
    };

    # storePath comes from programs.password-store's PASSWORD_STORE_DIR.
    pass-secret-service.enable = true;

  };

  # The boot-time desktop, one supervised systemd user unit per program; see
  # ../nixos-shared/home-manager/xmonad-autostart for why they hang off
  # xmonad-session.target rather than graphical-session.target.
  #
  # Which workspace each window lands on is xmonad's business, not systemd's:
  # myManageHook shifts them by WM_CLASS. The two windows that had no
  # distinguishing class of their own get an explicit instance-name marker
  # here, matched by the ws1Resources / ws4Resources rules in xmonad.hs.
  my.xmonadAutostart = {
    # WS1: the default tmux session -- tmx attaches to the one the xsession
    # wrapper pre-creates, or creates it if that failed.
    term-default.command =
      "${config.programs.ghostty.package}/bin/ghostty --x11-instance-name=ws1-default"
      + " -e ${pkgs.myScripts.tmx}/bin/tmx default";

    # WS2
    firefox.command = "${config.programs.firefox.finalPackage}/bin/firefox";

    # WS4. Deliberately a plain GUI emacs rather than an emacsclient against a
    # services.emacs daemon: emacs-config.el applies a good deal of its
    # appearance to the frame that exists at load time, of which a daemon has
    # none, so daemon-created frames come up looking nothing like this one.
    #
    # -name sets the WM_CLASS instance *and* freezes the title;
    # emacs-config.el clears the name again once the frame is up, which leaves
    # the marker in place and gives the buffer name back to the title bar.
    emacs-main.command = "${pkgs.emacs}/bin/emacs --name emacs-main";

    # WS8
    telegram.command = "${pkgs.telegram-desktop}/bin/Telegram";
    signal.command = "${pkgs.signal-desktop}/bin/signal-desktop";
    slack.command = "${pkgs.slack}/bin/slack";
    spotify.command = "${pkgs.spotify}/bin/spotify";
  };

  # Replaces the three hand-written files (.gtk-bookmarks, .gtkrc-2.0,
  # gtk-3.0/settings.ini). Note the bookmarks now land in the GTK3 path
  # $XDG_CONFIG_HOME/gtk-3.0/bookmarks rather than the GTK2-era ~/.gtk-bookmarks.
  gtk = {
    enable = true;

    gtk2.extraConfig = ''
      gtk-key-theme-name = "Emacs"
      gtk-cursor-theme-name = "Adwaita"
    '';

    gtk3 = {
      extraConfig = {
        gtk-key-theme-name = "Emacs";
        gtk-cursor-theme-name = "Adwaita";
      };

      bookmarks = [
        "file://${config.home.homeDirectory}/Downloads"
        "file://${config.home.homeDirectory}/Photos"
        "file://${config.home.homeDirectory}/Stuff/Today"
        "file://${config.home.homeDirectory}/Syncthing"
        # repos
        "file://${config.home.homeDirectory}/repos/clones"
        "file://${config.home.homeDirectory}/repos/nixos-config"
        # rclone FUSE
        "file://${config.home.homeDirectory}/mounts/rclone/premiumize"
        "file://${config.home.homeDirectory}/mounts/rclone/gdrive"
        "file://${config.home.homeDirectory}/mounts/rclone/gdrive/Ablage"
        "file://${config.home.homeDirectory}/mounts/rclone/gdrive-work"
      ];
    };
  };

  xdg = {
    mimeApps = {
      enable = true;
      associations.added = {
        "application/pdf" = [ "org.pwmt.zathura.desktop" ];
        "x-scheme-handler/tg" = [ "telegramdesktop.desktop" ];
        "x-scheme-handler/msteams" = [ "teams.desktop" ];
      };
      defaultApplications = {
        "application/pdf" = [ "org.pwmt.zathura.desktop" ];
        "inode/directory" = [ "emacs-dired.desktop" ];
        "x-scheme-handler/http" = [ "firefox.desktop" ];
        "x-scheme-handler/https" = [ "firefox.desktop" ];
        "text/html" = [ "firefox.desktop" ];
        "x-scheme-handler/tg" = [ "telegramdesktop.desktop" ];
        "x-scheme-handler/msteams" = [ "teams.desktop" ];
      };
    };
  };
}
