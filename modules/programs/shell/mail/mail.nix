{
  ...
}:
{
  flake.modules.nixos.mail =
    { pkgs, ... }:
    {
      environment.systemPackages = with pkgs; [
        isync
        msmtp
      ];

      home-manager.sharedModules = [
        {
          home.file = {
            ".mbsyncrc".source = ./mbsync/.gmail-mbsyncrc;
            ".config/msmtp/config".source = ./msmtp/gmail-config;
          };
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
