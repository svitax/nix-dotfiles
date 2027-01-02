{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.ai.mcp;

  # github-mcp-server only reads its token from an env var, so ask the
  # logged-in gh CLI for it at startup. The token stays in the keyring.
  # TODO: replace with a sops-nix or agenix secret.
  github-mcp = pkgs.writeShellApplication {
    name = "github-mcp";
    runtimeInputs = [
      pkgs.gh
      pkgs.github-mcp-server
    ];
    text = ''
      GITHUB_PERSONAL_ACCESS_TOKEN="$(gh auth token)"
      export GITHUB_PERSONAL_ACCESS_TOKEN
      exec github-mcp-server stdio
    '';
  };
in
{
  options.modules.ai.mcp = {
    enable = mkEnableOption "MCP servers";
  };

  config = lib.mkIf cfg.enable {
    programs.mcp = {
      enable = true;
      servers = {
        github.command = lib.getExe github-mcp;
        nixos.command = lib.getExe pkgs.mcp-nixos;
        agent-desktop = {
          command = lib.getExe pkgs.agent-desktop;
          args = [
            "mcp"
            "--headed"
          ];
        };
      };
    };
  };
}
