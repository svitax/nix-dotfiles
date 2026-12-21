{ inputs, ... }:
let
  packagesDir = inputs.self + /packages;
  entries = builtins.readDir packagesDir;

  emacsPackagesDir = inputs.self + /packages/emacs-packages;
  emacsEntries = builtins.readDir emacsPackagesDir;
in
{
  # Custom packages from packages/ directory
  packages =
    final: prev:
    let
      packages = builtins.listToAttrs (
        builtins.attrValues (
          builtins.mapAttrs (name: type: {
            name = builtins.replaceStrings [ ".nix" ] [ "" ] name;
            value = final.callPackage (packagesDir + "/${name}") { };
          }) entries
        )
      );

      # Warn when nixpkgs has caught up to or surpassed a local override.
      warnOutdated =
        name: pkg:
        let
          upstream = prev.${name} or { };
        in
        final.lib.warnIf
          (upstream ? version && pkg ? version && final.lib.versionAtLeast upstream.version pkg.version)
          "nixpkgs ${name} is at ${upstream.version} (>= local ${pkg.version}); consider removing it from packages/"
          pkg;

      # Add custom packages from packages/emacs-packages to the epkgs set
      emacsPackagesFor =
        emacs:
        (prev.emacsPackagesFor emacs).overrideScope (
          efinal: eprev:
          builtins.listToAttrs (
            builtins.attrValues (
              builtins.mapAttrs (name: type: {
                name = builtins.replaceStrings [ ".nix" ] [ "" ] name;
                value = efinal.callPackage (emacsPackagesDir + "/${name}") {
                  inherit (final) lib pkgs;
                  epkgs = efinal;
                };
              }) emacsEntries
            )
          )
        );
    in
    builtins.mapAttrs warnOutdated packages // { inherit emacsPackagesFor; };

  # Patches to packages
  # patches = final: prev: {}

  # Unstable nixpkgs
  unstable-packages = final: _prev: {
    unstable = import inputs.nixpkgs-unstable {
      system = final.system;
      config.allowUnfree = true;
    };
  };
}
