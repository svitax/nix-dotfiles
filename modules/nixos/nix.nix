{
  lib,
  config,
  inputs,
  ...
}:
let
  cfg = config.modules.nix;
in
{
  options.modules.nix = {
    enable = lib.mkEnableOption "Configures Nix options.";
  };

  config = lib.mkIf cfg.enable {
    nix.nixPath = [ "nixpkgs=${inputs.nixpkgs}" ]; # need for nixd
    nix.settings.experimental-features = [ "nix-command" "flakes" ];
    nix.settings.auto-optimise-store = true;

    nix.gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 14d";
    };

    # Allow unfree packages
    nixpkgs.config.allowUnfree = true;

    # Apply overlays
    nixpkgs.overlays = [
      inputs.self.overlays.packages
      inputs.self.overlays.patches
    ];
  };
}
