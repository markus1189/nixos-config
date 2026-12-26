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

  bukuOverlay = _: super: {
    # The 5.1.1 release still declares version 5.1, which fails nixpkgs'
    # pythonMetadataCheckPhase.
    buku = super.buku.overridePythonAttrs (_: {
      dontCheckPythonMetadata = true;
    });
  };

  # pypass passes the whole .gpg-id as one recipient and ignores gpg's exit
  # status, so with two ids pass-secret-service silently drops every new secret.
  pypassOverlay = _: super: {
    pythonPackagesExtensions = super.pythonPackagesExtensions ++ [
      (_: pySuper: {
        pypass = pySuper.pypass.overridePythonAttrs (old: {
          postPatch = (old.postPatch or "") + ''
            substituteInPlace pypass/passwordstore.py \
              --replace-fail "'-r', self.gpg_id," \
                "*[a for i in self.gpg_id.splitlines() for a in ('-r', i)]," \
              --replace-fail $'gpg.stdin.close()\n        gpg.wait()' \
                $'gpg.stdin.close()\n        if gpg.wait() != 0:\n            raise RuntimeError("gpg failed to encrypt " + passfile_path)'
          '';
        });
      })
    ];
  };
in
[
  wallpapersOverlay
  visidataOverlay
  xclipOverlay
  bukuOverlay
  pypassOverlay
]
