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
        notmuch
      ];

      home-manager.sharedModules = [
        {
          home.file = {
            ".mbsyncrc".source = ./mbsync/.gmail-mbsyncrc;
            ".config/msmtp/config".source = ./msmtp/gmail-config;
            ".notmuch-config".source = ./notmuch/.notmuch-config-gmail;
            "mail/.notmuch/hooks/pre-new" = {
              source = ./notmuch/pre-new;
              executable = true;
            };
            "mail/.notmuch/hooks/post-new" = {
              source = ./notmuch/post-new;
              executable = true;
            };
          };
        }
      ];

      systemd.user.services.mbsync = {
        description = "Mailbox synchronization service";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${pkgs.isync}/bin/mbsync -Va";
          ExecStartPost = "${pkgs.notmuch}/bin/notmuch new";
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
