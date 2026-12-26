# Global python3, so throwaway scripts don't need a `nix shell --expr` shebang.
#
# All of these are already in the system closure via other consumers (visidata's
# overlay, myScripts, garmin-connect); measured delta on p1g8 2026-08-14 was
# 0.4 MB for this env, plus 52 MB of python docs pulled by documentation.dev.
#
# No pip: it cannot write to the store, and `pip install --user` would shadow
# store packages out of ~/.local.
#
# Keep the copy of this list in claude/global-agent-instructions.md in sync.
{ pkgs, ... }:

let
  env = pkgs.python3.withPackages (
    ps: with ps; [
      beautifulsoup4
      defusedxml
      httpx
      lxml
      lz4
      matplotlib
      numpy
      openpyxl
      pandas
      pillow
      playwright
      psutil
      pygments
      pytest
      python-dateutil
      pyyaml
      requests
      rich
      scipy
      tiktoken
    ]
  );
in
{
  environment.systemPackages = [
    # documentation.dev installs `doc`, which fails to build without this link.
    # Drop once nixpkgs has 12ac6567 (https://github.com/NixOS/nixpkgs/issues/607229).
    (
      env
      // {
        doc = env.doc.overrideAttrs { preBuildSphinx = "ln -s Doc/tools tools"; };
      }
    )
  ];
}
