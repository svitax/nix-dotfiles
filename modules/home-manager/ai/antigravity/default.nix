{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.ai.antigravity;
in
{
  options.modules.ai.antigravity = {
    enable = mkEnableOption "Antigravity";
  };

  config = lib.mkIf cfg.enable {
    programs.antigravity-cli = {
      enable = true;
      enableMcpIntegration = true;
    };

    # TODO: use programs.antigravity-cli.plugins once home-manager has it
    # (nix-community/home-manager#9950).
    home.file.".gemini/config/plugins/pstack".source = "${pkgs.open-pstack}/plugins/pstack";
  };
}
