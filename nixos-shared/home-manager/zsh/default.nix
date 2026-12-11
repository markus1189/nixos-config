{
  config,
  lib,
  pkgs,
  ...
}:
let
  # Single source of truth is programs.password-store (laptop/home.nix).
  passDir = config.programs.password-store.settings.PASSWORD_STORE_DIR;
in
{
  programs.zsh = {
    enable = true;

    # compinit runs once, from /etc/zshrc (nixos-shared/zsh.nix). HM's default
    # completionInit would run it a second time at mkOrder 570 (~30ms, no gain).
    enableCompletion = false;
    # Per-shell directory stack: `cd -<TAB>` lists where this pane has been.
    setOptions = [
      "AUTO_PUSHD"
      "PUSHD_IGNORE_DUPS"
      "PUSHD_SILENT"
    ];
    history = rec {
      expireDuplicatesFirst = true;
      extended = true;
      ignoreDups = true;
      ignorePatterns = [ "rm *" ];
      ignoreSpace = true;
      save = 999999999;
      size = save;
      share = true;
    };

    shellAliases =
      let
        # Single source of truth for the GLaDOS persona; both harnesses take it
        # via --append-system-prompt.
        gladosPromptFile = pkgs.writeText "glados-prompt.txt" (
          builtins.readFile ../../claude/glados-prompt.txt
        );
        gladosFlag = ''--append-system-prompt "$(cat ${gladosPromptFile})"'';
        yolo = "--dangerously-skip-permissions";
        editorEnv = ''EDITOR="emacsclient -c -a vim"'';
        # Every claude entrypoint shares this; -plain differs only in persona.
        claudeEnv = "env ${editorEnv}";
        # only shell out to pass when the key isn't already in the environment
        requestyAgentKey = ''REQUESTY_API_KEY_CC="''${REQUESTY_API_KEY_CC:-$(pass api/requesty/agent)}"'';
      in
      {
        # The GLaDOS persona is the common case, so it gets the short names.
        # -plain keeps the same environment and drops only the persona.
        c = "${claudeEnv} claude ${gladosFlag}";
        cy = "${claudeEnv} claude ${yolo} ${gladosFlag}";
        # Continue / resume, the two ways a session usually starts. -r takes an
        # optional session id, so bare `cyr` opens the picker and `cyr <id>`
        # goes straight there.
        cyc = "${claudeEnv} claude ${yolo} ${gladosFlag} --continue";
        cyr = "${claudeEnv} claude ${yolo} ${gladosFlag} --resume";
        c-plain = "${claudeEnv} claude";
        cy-plain = "${claudeEnv} claude ${yolo}";

      }
      //
        lib.mapAttrs'
          (k: lvl: lib.nameValuePair "cy${k}" "${claudeEnv} claude ${yolo} ${gladosFlag} --effort ${lvl}")
          {
            h = "high";
            x = "xhigh";
            m = "max";
          }
      // {
        oc = "env ${requestyAgentKey} opencode2 --standalone --auto";

        pi = "env ${requestyAgentKey} npx -y --ignore-scripts @earendil-works/pi-coding-agent";

        pi-glados = "env ${requestyAgentKey} npx -y --ignore-scripts @earendil-works/pi-coding-agent ${gladosFlag}";
      }
      # `settings` defaults to {} independent of programs.password-store.enable
      # (home-manager derives it from home.stateVersion and only feeds the
      # legacy default to the module's own internals), so hosts that do not set
      # PASSWORD_STORE_DIR -- nuc -- would hit "attribute missing" on passDir.
      # optionalAttrs keeps that binding unforced there; laptop/home.nix sets
      # it, so the alias set on p1/p1g8 is unchanged.
      // lib.optionalAttrs (config.programs.password-store.settings ? PASSWORD_STORE_DIR) {
        "aws-vault" = "aws-vault --backend=pass --pass-dir=${passDir} --pass-cmd=pass --pass-prefix=aws";
      };

    # mkOrder 1050: after the starship/direnv/atuin init lines other modules
    # contribute at default order 1000 (as an imported module this config
    # would otherwise sort before them; inline in home.nix it came after),
    # but before the alias block HM emits at order 1100.
    initContent = lib.mkOrder 1050 ''
      # cdt: Create Date-organized directory and cd into it
      # Inspired by HN user tetha's 'mkstuff' workflow (Feb 2026)
      # Canonical entrypoint is ~/Stuff/Today, maintained by stuff-today
      # Usage: cdt -> ~/Stuff/2026-02/13-<host>
      # cd's into the resolved path so $PWD and shell history keep the date
      function cdt() {
        local target
        target=$(${pkgs.myScripts.stuffToday}/bin/stuff-today) || return
        cd "$target" || return
      }

      # cdp/cdn [N]: previous/next existing day dir, from the one you're in
      # (else Today's target); each DD-* dir is one step. Leaves Today alone.
      # Lists the landing dir: stepping through days is usually a search.
      function cdp() {
        local target
        target=$(${pkgs.myScripts.stuffToday}/bin/stuff-today --prev "$@") || return
        cd "$target" && _stuff_ls
      }
      function cdn() {
        local target
        target=$(${pkgs.myScripts.stuffToday}/bin/stuff-today --next "$@") || return
        cd "$target" && _stuff_ls
      }

      # Grid of $PWD with dated screenshots (YYYY-MM-DD_HH-MM[_N].png, as
      # the screenshot tool names them) folded into one summary line.
      # Flameshot saves to screenshots/, which stuff-today creates every day,
      # so an empty one is hidden; root-level shots are the older layout.
      function _stuff_ls() {
        emulate -L zsh
        setopt extended_glob null_glob
        local -a dirs shots files
        local pat='<->-<->-<->_<->-<->(_<->|).png'
        dirs=( *(/) )
        shots=( $~pat(.) screenshots/$~pat(.) )
        local -a empty=( screenshots(/^F) )
        (( $#empty )) && dirs=( ''${dirs:#screenshots} )
        files=( *(^/) )
        files=( ''${files:|shots} )
        (( $#dirs )) && ${pkgs.eza}/bin/eza -d --classify=always $dirs
        (( $#dirs && $#files )) && print
        (( $#files )) && ${pkgs.eza}/bin/eza $files
        if (( $#shots )); then
          local -a names=( ''${(o)shots:t} )
          local from=''${names[1]#*_} to=''${names[-1]#*_}
          print "\n+ $#shots screenshots ''${''${from[1,5]}/-/:}–''${''${to[1,5]}/-/:} ($(du -ch $shots | tail -1 | cut -f1))"
        fi
      }

      # cdff [query]: fuzzy-pick a file from any day dir, newest first, cd to
      # it and leave its absolute path on the command line. Depth 4 = one
      # subdir level; deeper trees (project checkouts) would bury notes ~15:1.
      function cdff() {
        local pick
        pick=$(cd ~/Stuff && ${pkgs.fd}/bin/fd -t f --max-depth 4 . 20* | sort -r \
          | fzf --height 60% --layout=reverse --border --scheme=path --query="$*" \
                --preview '${pkgs.bat}/bin/bat --color=always --style=plain --line-range=:80 {}') || return
        local abs=~/Stuff/$pick
        cd ''${abs:h} && _stuff_ls && print -z -- ''${(q)abs}
      }

      # Fuzzy find a directory in Stuff and jump to it
      function cdf() {
        local dir
        dir=$(find ~/Stuff -mindepth 2 -maxdepth 2 -type d 2>/dev/null | fzf --height 40% --layout=reverse --border --preview 'ls -A {1}')
        [ -n "$dir" ] && cd "$dir"
      }

      # Force plain file completion on C-x f, bypassing context-aware completers
      zle -C complete-files complete-word _generic
      zstyle ':completion:complete-files:*' completer _files
      bindkey '^Xf' complete-files

      # Alt+Enter: prepend `cdt; ` to the current buffer and submit.
      # Empty buffer runs `cdt` on its own.
      function cdt-then-accept() {
        if [[ -z "$BUFFER" ]]; then
          BUFFER="cdt"
        else
          BUFFER="cdt; $BUFFER"
        fi
        zle accept-line
      }
      zle -N cdt-then-accept
      bindkey '^[^M' cdt-then-accept
    '';
  };
}
