{ inputs, ... }:
{
  systems = inputs.nixpkgs.lib.systems.flakeExposed;

  perSystem =
    { pkgs, ... }:
    {
      devShells.default = pkgs.mkShell {
        packages = [
          pkgs.gnumake
          pkgs.nh
        ];
      };
    };
}
