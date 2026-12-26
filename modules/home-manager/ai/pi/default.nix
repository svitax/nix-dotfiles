{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.ai.pi;
in
{
  options.modules.ai.pi = {
    enable = mkEnableOption "Pi";
  };

  config = lib.mkIf cfg.enable {
    programs.pi-coding-agent = {
      enable = true;
      settings = {
        defaultProvider = "ocak";
        defaultModel = "muse-glimmer-1.5-30b";
        defaultThinkingLevel = "low";
        defaultTools = [
          "+grep"
          "+find"
          "+ls"
        ];
        packages = [ "${pkgs.piPackages.pi-web-access}/lib/node_modules/pi-web-access" ];
        compaction.modelOverrides."ocak/muse-glimmer-1.5-30b".reserveTokens = 65536;
      };
      models.providers.ocak = {
        baseUrl = "http://127.0.0.1:8081/v1";
        api = "openai-completions";
        apiKey = "local";
        models = [
          {
            id = "muse-glimmer-1.5-30b";
            name = "Muse Glimmer 1.5 30B (local)";
            reasoning = true;
            thinkingLevelMap = {
              off = null;
              minimal = null;
              low = "low";
              medium = "medium";
              high = "high";
              xhigh = "xhigh";
            };
            contextWindow = 131072;
            maxTokens = 16384;
          }
        ];
      };
    };

    xdg.configFile."pi/web-search.json".source = ./web-search.json;
    home.file.".pi/agent/web-search.json".source = ./web-search.json;
  };
}
