{
  config,
  lib,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.ai.codex;
in
{
  options.modules.ai.codex = {
    enable = mkEnableOption "Codex";
  };

  config = lib.mkIf cfg.enable {
    programs.codex = {
      enable = true;
      enableMcpIntegration = true;
    };
  };
}
