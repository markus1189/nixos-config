args@{
  ghostty,
  autorandr,
  bukuRun,
  dunst,
  centerMouse,
  clipcat,
  emacsAnywhere,
  flameshot,
  lockScreen,
  flameshotOcr,
  lib,
  replaceVars,
  pamixer,
  playerctl,
  rofi,
  rofiFilePicker,
  systemd,
  tmx,
  warpd,
  xdotool,
  xkill,
  xmobar,
  xmobarLower,
  xmobarUpper,
  xmonadReset,
  # custom script
  recordScript,
}:

let
  inherit (lib) concatStringsSep toLower optional;
  inherit (builtins) toJSON;
  pickerKey =
    l:
    let
      mask = if toLower l.key == l.key then "0" else "shiftMask";
      flags =
        optional (l.follow or false) "-L"
        ++ optional (l ? depth) "-d ${toString l.depth}"
        ++ map (e: "-e ${e}") (l.ext or [ ]);
      cmd = concatStringsSep " " (
        [ "${rofiFilePicker}/bin/rofiFilePicker" ] ++ flags ++ [ ''"${l.root}"'' l.name ]
      );
    in
    "((${mask}, xK_${toLower l.key}), spawn ${toJSON cmd}),";
in
replaceVars ./xmonad.hs (
  builtins.removeAttrs args [
    "lib"
    "replaceVars"
    "rofiFilePicker"
  ]
  // {
    recordScript = "${recordScript}/bin/recordScript";
    pickerKeys = concatStringsSep "\n          " (map pickerKey (import ./picker-locations.nix));
  }
)
