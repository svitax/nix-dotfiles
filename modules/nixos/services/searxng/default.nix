{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.services.searxng;

  on = name: {
    inherit name;
    disabled = false;
  };
  off = name: {
    inherit name;
    disabled = true;
  };
  relevance = name: {
    inherit name;
    api_sort = "relevance";
  };
  packagesOnly = name: {
    inherit name;
    categories = [ "packages" ];
  };
in
{
  options.modules.services.searxng = {
    enable = mkEnableOption "SearXNG";
  };

  config = lib.mkIf cfg.enable {
    systemd.services.searx.restartTriggers = [ (builtins.toJSON config.services.searx.settings) ];

    systemd.services.searx-secret = {
      description = "Generate the SearXNG secret key";
      requiredBy = [ "searx-init.service" ];
      before = [ "searx-init.service" ];
      unitConfig.ConditionPathExists = "!/var/lib/searx-secret/secret.env";
      serviceConfig = {
        Type = "oneshot";
        StateDirectory = "searx-secret";
        StateDirectoryMode = "0700";
        UMask = "0077";
      };
      script = ''
        echo "SEARX_SECRET_KEY=$(${lib.getExe pkgs.openssl} rand -hex 32)" > "$STATE_DIRECTORY/secret.env.tmp"
        mv "$STATE_DIRECTORY/secret.env.tmp" "$STATE_DIRECTORY/secret.env"
      '';
    };

    services.searx = {
      enable = true;
      environmentFile = "/var/lib/searx-secret/secret.env";
      settings = {
        general.contact_url = "https://github.com/svitax";
        server = {
          bind_address = "127.0.0.1";
          port = 8888;
          secret_key = "$SEARX_SECRET_KEY";
          limiter = false;
        };
        search.formats = [
          "html"
          "json"
        ];
        outgoing.request_timeout = 5;
        hostnames = {
          remove = [
            "(.*\\.)?pinterest\\.[a-z.]+$"
            "(.*\\.)?facebook\\.com$"
            "(.*\\.)?instagram\\.com$"
            "(.*\\.)?tiktok\\.com$"
          ];
          low_priority = [
            "(.*\\.)?msn\\.com$"
            "(.*\\.)?yahoo\\.com$"
            "(.*\\.)?quora\\.com$"
            "(.*\\.)?linkedin\\.com$"
            "(.*\\.)?wikihow\\.com$"
            "(.*\\.)?w3schools\\.com$"
            "(.*\\.)?geeksforgeeks\\.org$"
            "(.*\\.)?tutorialspoint\\.com$"
          ];
        };
        engines = [
          {
            name = "yandex";
            disabled = false;
            categories = [
              "general"
              "it"
            ];
          }
          {
            name = "keenable";
            disabled = false;
            inactive = false;
            categories = [
              "general"
              "it"
            ];
          }
          (off "google cse")
          {
            name = "wikipedia";
            display_type = [
              "infobox"
              "list"
            ];
          }
          (off "wikidata")
          {
            name = "purili";
            disabled = false;
            inactive = false;
            weight = 0.3;
          }
          {
            name = "readerfunded";
            disabled = false;
            inactive = false;
            weight = 0.3;
          }

          (off "google scholar")
          (off "openairedatasets")
          (on "openalex")

          (off "reuters")
          (off "wikinews")
          (off "duckduckgo news")
          (on "qwant news")

          (relevance "stackoverflow")
          (relevance "superuser")
          (relevance "askubuntu")
          (on "hackernews")
          (on "nixos wiki")
          (off "arch linux wiki")
          (off "gentoo")
          (off "mdn")
          (packagesOnly "docker hub")
          (off "pypi")
          {
            name = "ecosystems";
            inactive = false;
            contact_email = "svitaxiom@gmail.com";
            categories = [ "packages" ];
          }
          (packagesOnly "hoogle")

          (off "tootfinder")
          (off "mastodon users")
          (off "mastodon hashtags")
          (off "lemmy users")
          (off "lemmy communities")
          {
            name = "lemmy posts";
            base_url = "https://lemmy.world/";
          }
          {
            name = "lemmy comments";
            base_url = "https://lemmy.world/";
          }
          {
            name = "boardreader";
            disabled = false;
            categories = [ "social media" ];
          }

          (off "duckduckgo images")
          (off "duckduckgo videos")
          (off "google cse images")
          (off "pinterest")
          (on "google images")
          (on "yandex images")
          (on "openverse")
          (off "piratebay")
          (off "bt4g")
          (off "kickass")
          (off "solidtorrents")
          (on "apple maps")

          {
            name = "ahmia";
            inactive = true;
          }
          {
            name = "torch";
            inactive = true;
          }
        ];
      };
    };
  };
}
