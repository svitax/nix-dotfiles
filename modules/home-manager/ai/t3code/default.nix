{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.ai.t3code;
  jsonFormat = pkgs.formats.json { };
  userDataDir = "${config.home.homeDirectory}/.t3/userdata";
  hasDesktop = lib.any (de: de.enable) (lib.attrValues config.modules.desktop.desktop-environments);
in
{
  options.modules.ai.t3code = {
    enable = mkEnableOption "T3 Code";
  };

  config = lib.mkIf cfg.enable {
    programs.t3code = {
      enable = true;
      server.enable = true;

      package = pkgs.t3code.override {
        t3code-unwrapped = pkgs.t3code.unwrapped.overrideAttrs (old: {
          env = (old.env or { }) // {
            T3CODE_RELAY_URL = "https://relay.t3.codes";
            T3CODE_CLERK_PUBLISHABLE_KEY = "pk_live_Y2xlcmsudDMuY29kZXMk";
            T3CODE_CLERK_JWT_TEMPLATE = "t3-relay";
            T3CODE_CLERK_CLI_OAUTH_CLIENT_ID = "hzxSgY2cH10sDU2r";
          };
        });
        enableClaude = config.modules.ai.claude-code.enable;
      };
    };

    systemd.user.services.t3code = lib.mkIf hasDesktop {
      Unit = {
        After = [ "graphical-session.target" ];
        PartOf = [ "graphical-session.target" ];
      };
      Install.WantedBy = lib.mkForce [ "graphical-session.target" ];
    };

    home.activation.t3codeDesktopSettings = lib.hm.dag.entryAfter [ "linkGeneration" ] (
      lib.hm.generators.mkImpureConfigMerger {
        inherit pkgs;
        format = "json";
        empty = "{}";
        jqOperation = "$dynamic * $static";
        path = "${userDataDir}/desktop-settings.json";
        staticSettings = jsonFormat.generate "t3code-desktop-settings" {
          localEnvironmentEnabled = false;
        };
      }
    );

    home.file.".local/share/applications/com.t3tools.T3Code.desktop" = {
      force = true;
      text = ''
        [Desktop Entry]
        Type=Application
        Name=T3 Code (Beta)
        Exec=${lib.getExe' config.programs.t3code.package "t3code-desktop"} %U
        Terminal=false
        NoDisplay=true
        MimeType=x-scheme-handler/t3code;
      '';
    };

    xdg.mimeApps.defaultApplications."x-scheme-handler/t3code" = "com.t3tools.T3Code.desktop";
  };
}
