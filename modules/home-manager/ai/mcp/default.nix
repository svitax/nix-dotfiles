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
  github-mcp = pkgs.writeShellScript "github-mcp" ''
    export GITHUB_PERSONAL_ACCESS_TOKEN="$(${lib.getExe pkgs.gh} auth token)"
    exec ${lib.getExe pkgs.github-mcp-server} stdio
  '';
in
{
  options.modules.ai.mcp = {
    enable = mkEnableOption "MCP servers";
  };

  config = lib.mkIf cfg.enable {
    programs.mcp = {
      enable = true;
      servers.github.command = "${github-mcp}";
    };
  };
}
