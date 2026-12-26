{ inputs, ... }:
let
  inherit (inputs.nixpkgs) lib;

  packagesDir = inputs.self + /packages;

  isPackage =
    dir: name: type:
    if type == "directory" then
      builtins.pathExists (dir + "/${name}/default.nix")
    else
      lib.hasSuffix ".nix" name;

  packagesIn =
    callPackage: dir: args:
    lib.mapAttrs' (name: _: {
      name = lib.removeSuffix ".nix" name;
      value = callPackage (dir + "/${name}") args;
    }) (lib.filterAttrs (isPackage dir) (builtins.readDir dir));

  packageSets = removeAttrs (lib.filterAttrs (
    name: type: type == "directory" && !isPackage packagesDir name type
  ) (builtins.readDir packagesDir)) [ "emacs-packages" ];
in
{
  # Custom packages from packages/ directory
  packages =
    final: prev:
    let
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
          packagesIn efinal.callPackage (packagesDir + "/emacs-packages") {
            inherit (final) lib pkgs;
            epkgs = efinal;
          }
        );
    in
    builtins.mapAttrs warnOutdated (packagesIn final.callPackage packagesDir { })
    // lib.mapAttrs (
      name: _:
      let
        dir = packagesDir + "/${name}";
      in
      if prev ? ${name} then
        prev.${name}.overrideScope (sfinal: _: packagesIn sfinal.callPackage dir { })
      else
        packagesIn final.callPackage dir { }
    ) packageSets
    // {
      inherit emacsPackagesFor;
    };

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
