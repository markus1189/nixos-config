{
  config,
  lib,
  pkgs,
  ...
}:

{
  imports = [
    ./hardware-configuration.nix
    ../laptop/laptop.nix
    ./p1.nix
    ../nixos-shared/auto-upgrade.nix
  ];

  # Secret is wg-nyc-p1.age, but this host's hostname is nixos-p1 —
  # so the wgProfile default (hostName) would miss.
  my.wgProfile = "p1";

  # 30d (auto-upgrade.nix) spans several nixpkgs bumps; the 2026-12-01 one alone
  # held 48 GB, disk 94% full on 2026-12-28.
  nix.gc.options = lib.mkForce "--delete-older-than 10d";

  home-manager.users.${config.my.userName}.imports = [ ./home.nix ];

}
