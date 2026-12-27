{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.services.ocak;

  models = pkgs.linkFarm "ocak-models" [
    {
      name = "models-preset.ini";
      path = pkgs.writeText "models-preset.ini" ''
        version = 1

        [muse-glimmer-1.5]
        temp = 1.0
        top-p = 0.95
        top-k = 64
      '';
    }
    {
      name = "muse-glimmer-1.5.gguf";
      path = pkgs.fetchurl {
        url = "https://huggingface.co/unsloth/Muse-Glimmer-1.5-30B-GGUF/resolve/main/Muse-Glimmer-1.5-30B-UD-IQ2_XXS.gguf";
        hash = "sha256-5HvZar158ne4anOGm4zc0pI2uKOikpQK/2CM9eqSEzk=";
      };
    }
    {
      name = "mmproj-Muse-Glimmer-1.5-30B-INT4.gguf";
      path = pkgs.fetchurl {
        url = "https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B-GGUF/resolve/916bf4e6737f6e99751310a7d4c569f21da516aa/mmproj-Muse-Glimmer-1.5-30B-INT4.gguf";
        hash = "sha256-e3zK8NBXMtQsbEGt0WYWCGz/30JsfFW5Rg24JCnaKCc=";
      };
    }
  ];

  drafter =
    pkgs.runCommand "dflash-muse-glimmer-1.5-30b.gguf"
      {
        nativeBuildInputs = [ pkgs.llama-cpp ];
        src = pkgs.fetchurl {
          url = "https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B-GGUF/resolve/916bf4e6737f6e99751310a7d4c569f21da516aa/dflash-Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf";
          hash = "sha256-9gq23uEIfYMM6hYei5qgGQ/k4d2FenjKqJKqJmT0YdI=";
        };
      }
      ''
        llama-quantize --allow-requantize \
          --tensor-type ffn_up=q2_k --tensor-type ffn_gate=q2_k --tensor-type ffn_down=q2_k \
          --tensor-type attn_conv_proj=q8_0 --tensor-type ffn_conv_proj=q8_0 \
          --tensor-type selector_predecessor=bf16 --tensor-type selector_successor=bf16 \
          --tensor-type selector_hidden=bf16 \
          $src $out Q4_K_M $NIX_BUILD_CORES
      '';
in
{
  options.modules.services.ocak = {
    enable = mkEnableOption "Ocak";
  };

  config = lib.mkIf cfg.enable {
    systemd.services.ocak = {
      description = "Ocak LLM server";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ];
      environment = {
        XDG_CACHE_HOME = "/var/cache/ocak";
        OCAK_DFLASH_MODEL = drafter;
        OCAK_DFLASH_GTT = "0";
        OCAK_KV_QUANT = "hq4";
        OCAK_SWA_LEASES = "4";
      };
      serviceConfig = {
        ExecStart = lib.escapeShellArgs [
          (lib.getExe' pkgs.ocak "ocakd")
          "--models-dir"
          models
          "--port"
          "8081"
          "--max-ctx"
          "131072"
          "--kv-pages"
          "8208"
          "--sleep-idle-seconds"
          "3600"
        ];
        DynamicUser = true;
        CacheDirectory = "ocak";
        SupplementaryGroups = [
          "render"
          "video"
        ];
        Restart = "on-failure";
        CPUWeight = 50;
        Nice = 10;
      };
    };
  };
}
