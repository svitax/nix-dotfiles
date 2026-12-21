{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption;

  cfg = config.modules.ai.antigravity;

  # TODO: drop the patch once ericlitman/open-pstack#325 is merged, and use
  # programs.antigravity-cli.plugins once home-manager has it
  # (nix-community/home-manager#9950).
  open-pstack = pkgs.applyPatches {
    src = pkgs.fetchFromGitHub {
      owner = "ericlitman";
      repo = "open-pstack";
      rev = "30383d5d8f5ed519fb80950d89485aaf4e782900";
      hash = "sha256-nidTTnlFqZ9JpUzCBAJ5UnTqSU3jxABmB17vogQQjtU=";
    };
    patches = [
      (pkgs.fetchurl {
        name = "open-pstack-325.diff";
        url = "https://github.com/StrivingLee/open-pstack/compare/30383d5d8f5ed519fb80950d89485aaf4e782900...cd0e71e10a157c0ac9533cc306dd377dd407f163.diff";
        hash = "sha256-arLA9t9jSjgFpyvsdYxivkBNIZRN6dafiMquxhUsy7E=";
      })
    ];
  };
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

    home.file.".gemini/config/plugins/pstack".source = "${open-pstack}/plugins/pstack";
  };
}
