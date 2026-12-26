inputs:
let
  wallpapersOverlay = _: _: {
    markus-wallpapers = {
      orange-cube-left = ./assets/wallpapers/orange-cube-6x5-left.png;
      orange-cube-right = ./assets/wallpapers/orange-cube-6x5-right.png;
      orange-cube-internal = ./assets/wallpapers/orange-cube-16x9.png;
    };
  };

  visidataOverlay =
    self: super:
    let
      # everything else visidata needs is already in nixpkgs' `dependencies`
      pypkgs = with self.python3Packages; [
        pytimeparse
        tomli
      ];
    in
    {
      visidata =
        builtins.trace
          "INFO: Using visidata overlay for more python packages and develop branch [${inputs.visidata.lastModifiedDate} @ ${inputs.visidata.shortRev}]"
          super.visidata.overridePythonAttrs
          (old: {
            dependencies = old.dependencies ++ pypkgs;
            src = inputs.visidata;
            doCheck = false;
          });
    };

  xclipOverlay = _: super: {
    xclip = builtins.trace "INFO: Using xclip overlay for newer version" super.xclip.overrideAttrs (_: {
      version = inputs.xclip.shortRev;
      src = inputs.xclip;
    });
  };

  # nixpkgs' new pythonMetadataCheckPhase fails on both.
  pythonMetadataOverlay = _: super: {
    # The 5.1.1 release still declares version 5.1.
    buku = super.buku.overridePythonAttrs (_: {
      dontCheckPythonMetadata = true;
    });
    # Drop once https://github.com/NixOS/nixpkgs/pull/607276 is in our nixpkgs.
    deluge = super.deluge.overridePythonAttrs (_: {
      pname = "deluge";
    });
  };
in
[
  wallpapersOverlay
  visidataOverlay
  xclipOverlay
  pythonMetadataOverlay
]
