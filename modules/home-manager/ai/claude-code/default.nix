{
  config,
  lib,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.ai.claude-code;
in
{
  options.modules.ai.claude-code = {
    enable = mkEnableOption "Claude Code";
  };

  config = lib.mkIf cfg.enable {
    programs.claude-code = {
      enable = true;
      enableMcpIntegration = true;
      settings = {
        theme = "auto";
        autoMemoryEnabled = false;
        attribution = {
          commit = "";
          pr = "";
        };
        extraKnownMarketplaces.open-pstack.source = {
          source = "github";
          repo = "ericlitman/open-pstack";
        };
        enabledPlugins."pstack@open-pstack" = true;
      };
    };
  };
}
