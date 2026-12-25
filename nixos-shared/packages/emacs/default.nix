{
  emacs,
  replaceVars,
  runCommandLocal,
  plantuml,
  mermaid-cli,
  rumdl,
  myScripts,
  elispSrcs,
}:

let
  emacsConfig = replaceVars ./emacs-config.el {
    inherit plantuml rumdl mermaid-cli;
    inherit (myScripts) stuffToday;
  };

  myEmacsConfig = runCommandLocal "create-my-emacs-config" { } ''
    mkdir -p $out/share/emacs/site-lisp
    cp ${emacsConfig} $out/share/emacs/site-lisp/default.el
  '';
  quick-yes = runCommandLocal "install-quick-yes" { } ''
    mkdir -p $out/share/emacs/site-lisp
    cp ${./quick-yes.el} $out/share/emacs/site-lisp/quick-yes.el
  '';
  # Tested by checks.mh-annotate-ert, which loads it from here.
  mh-annotate = runCommandLocal "install-mh-annotate" { } ''
    mkdir -p $out/share/emacs/site-lisp
    cp ${./mh-annotate.el} $out/share/emacs/site-lisp/mh-annotate.el
  '';
  # Single-file elisp packages without a MELPA recipe; sources are flake
  # inputs (see flake.nix), so they move with `nix flake update`.
  # Upstream has been dormant since 2015 and predates the `lexical-binding'
  # cookie Emacs 31 warns about at load time; the file byte-compiles clean
  # under lexical binding, so add the cookie to the first line on the way in.
  iy-go-to-char = runCommandLocal "install-iy-go-to-char" { } ''
    mkdir -p $out/share/emacs/site-lisp
    sed '1s/$/ -*- lexical-binding: t -*-/' \
      ${elispSrcs.iy-go-to-char}/iy-go-to-char.el \
      > $out/share/emacs/site-lisp/iy-go-to-char.el
  '';
in
emacs.pkgs.withPackages (
  epkgs:
  (
    with epkgs.melpaPackages;
    with epkgs.elpaPackages;
    with epkgs;
    [
      treesit-grammars.with-all-grammars

      annotate
      auctex
      avy
      bats-mode
      beacon
      cape
      consult
      consult-project-extra
      corfu
      dash
      deadgrep
      dhall-mode
      diff-hl
      dirvish
      envrc
      dogears
      dockerfile-mode
      docker
      doom-themes
      eat
      elfeed
      elfeed-summary
      elfeed-score
      embark
      embark-consult
      emmet-mode
      eros
      evil
      evil-numbers
      expand-region
      f
      format-all
      epkgs.melpaPackages.fasd
      find-temp-file
      flymake-collection
      gcmh
      git-link
      git-timemachine
      go-mode
      go-complete
      groovy-mode
      haskell-mode
      hl-anything
      hledger-mode
      hydra
      ialign
      ibuffer-vc
      iedit
      itail
      iy-go-to-char
      js2-refactor
      js2-mode
      json-mode
      jsonnet-mode
      just-mode
      jq-mode
      kind-icon
      lua-mode
      log4j-mode
      mh-annotate
      ##########
      # LSP mode
      lsp-mode
      lsp-haskell
      lsp-metals
      lsp-pyright
      lsp-treemacs
      lsp-ui
      dap-mode
      ##########
      markdown-mode
      mermaid-mode
      markdown-preview-mode
      marginalia
      magit
      move-text
      multiple-cursors
      nerd-icons
      nix-mode
      ob-mermaid
      orderless
      org-drill
      ormolu
      ox-jira
      ox-clip
      pcre2el
      plantuml-mode
      protobuf-mode
      quick-yes
      restclient
      rg
      s
      sbt-mode
      scala-mode
      scala-ts-mode
      string-inflection
      strace-mode
      persistent-scratch
      pdf-tools
      posframe
      rust-mode
      rainbow-delimiters
      smartparens
      systemd
      terraform-mode
      transpose-frame
      treemacs
      typescript-mode
      verb
      vertico
      visual-regexp
      web-mode
      with-editor
      yaml-mode
      yasnippet
      undo-fu
      undo-fu-session
      vundo
      csv-mode
      rainbow-mode
      myEmacsConfig
    ]
    # MELPA builds gptel from git HEAD; a bare `gptel` would resolve to the
    # NonGNU release, since the innermost `with epkgs` wins.
    ++ [ melpaPackages.gptel ]
  )
)
