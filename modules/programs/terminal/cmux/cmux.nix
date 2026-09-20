{ ... }:
{
  flake.modules.homeManager.cmux =
    { pkgs, lib, ... }:
    {
      home.packages = [ pkgs.cmux ];

      # Do not relaunch Pi/Claude/etc. when cmux restores a prior workspace.
      # Keep this file-managed so the setting survives Home Manager rebuilds.
      home.file.".config/cmux/cmux.json".text = builtins.toJSON {
        terminal.autoResumeAgentSessions = false;

        # Keep terminal hyperlinks (including Pi's OSC 8 links) in macOS's
        # default browser rather than cmux's embedded browser.
        browser = {
          openTerminalLinksInCmuxBrowser = false;
          interceptTerminalOpenCommandInCmuxBrowser = false;
        };
      };

      # cmux uses Ghostty's terminal backend. Invoke Nix's Bash directly,
      # rather than macOS's legacy /bin/bash (3.2).
      programs.ghostty.settings.command = "${pkgs.bashInteractive}/bin/bash --login";

      # cmux uses Sparkle independently of Nix. Keep its release checks and
      # self-updater disabled; upgrades are managed by the flake instead.
      home.activation.disableCmuxSparkleUpdates = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        $DRY_RUN_CMD /usr/bin/defaults write com.cmuxterm.app SUEnableAutomaticChecks -bool false
        $DRY_RUN_CMD /usr/bin/defaults write com.cmuxterm.app SUAutomaticallyUpdate -bool false
      '';
    };
}
