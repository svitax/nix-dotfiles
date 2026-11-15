{ inputs, ... }:
{
  systems = inputs.nixpkgs.lib.systems.flakeExposed;

  perSystem =
    { config, pkgs, ... }:
    {
      devShells.default = pkgs.mkShell {
        shellHook = config.pre-commit.installationScript;
        packages = [
          pkgs.gnumake
          pkgs.nh
        ];
      };
    };
}
