{ pkgs, ... }:

{
  # No Install section: runs only while toggled on from xmonad (mod-F9).
  systemd.user.services.mouse-jiggle = {
    Unit = {
      Description = "Mouse jiggle (toggled from xmonad)";
      After = [ "graphical-session.target" ];
      PartOf = [ "graphical-session.target" ];
    };
    Service.ExecStart = "${pkgs.myScripts.mouseJiggle}/bin/mouseJiggle";
  };
}
