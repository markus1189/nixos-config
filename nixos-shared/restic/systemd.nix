{
  config,
  lib,
  pkgs,
  ...
}:

{
  options.my.resticPhotoBackupDir = lib.mkOption {
    type = lib.types.str;
    description = "Directory the nightly restic photo backup archives";
  };

  config = {
    systemd = {
      services = {
        # healthchecks.io mailed DOWN on 2026-09-14, among a stream of
        # zwift-weight-sync alerts; the backup stayed stuck until 10-03.
        "notify-restic-failure@" = {
          description = "telegram notification about failed %i";
          serviceConfig = {
            Type = "oneshot";
            User = config.my.userName;
            Group = "users";
            ExecStart = "${pkgs.notifySendTelegram}/bin/notifySendTelegram '${config.networking.hostName}: %i failed'";
          };
        };

        resticPhotoBackup = {
          description = "Restic photo backup (${config.my.resticPhotoBackupDir})";
          onFailure = [ "notify-restic-failure@%p.service" ];
          # An empty mountpoint snapshots as 0 B and displaces real snapshots
          # from the forget policy.
          unitConfig.RequiresMountsFor = [ config.my.resticPhotoBackupDir ];
          script = "${pkgs.resticPhotoBackup}/bin/restic-photo-backup ${config.my.resticPhotoBackupDir}";
          startAt = "*-*-* 00:01:00";
          # The timer never starts a unit that is still active: without a limit
          # one hung run blocks all later ones.
          serviceConfig.RuntimeMaxSec = "20h";
        };

        resticPhotoForget = {
          description = "Restic photo forget";
          onFailure = [ "notify-restic-failure@%p.service" ];
          script = "${pkgs.resticPhotoForget}/bin/restic-photo-forget";
          startAt = "Wed, 5:00:00";
          serviceConfig.RuntimeMaxSec = "12h";
        };

        resticPhotoCheck = {
          description = "Restic photo repository check";
          onFailure = [ "notify-restic-failure@%p.service" ];
          script = "${pkgs.resticPhotoCheck}/bin/restic-photo-check";
          # First Saturday of the month. check locks the repository, so the
          # limit ends it before the backup at 00:01.
          startAt = "Sat *-*-01..07 06:00:00";
          serviceConfig.RuntimeMaxSec = "16h";
        };
      };
    };
  };
}
