{
  ...
}:
{
  flake.modules.nixos.mail =
    { pkgs, ... }:
    {
      environment.systemPackages = [ pkgs.isync ];

      home-manager.sharedModules = [
        {
          home.file.".mbsyncrc".source = ./mbsync/.gmail-mbsyncrc;
        }
      ];

      systemd.user.services.mbsync = {
        description = "Mailbox synchronization service";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${pkgs.isync}/bin/mbsync -Va";
        };
        wantedBy = [ "default.target" ];
      };

      systemd.user.timers.mbsync = {
        description = "Mailbox synchronization timer";
        timerConfig = {
          OnBootSec = "2m";
          OnUnitActiveSec = "2m";
          Unit = "mbsync.service";
        };
        wantedBy = [ "timers.target" ];
      };
    };
}
