{ inputs, ... }:
let
  inherit (inputs.nixpkgs) lib;

  packagesDir = ../packages;

  isPackage =
    dir: name: type:
    if type == "directory" then
      builtins.pathExists (dir + "/${name}/default.nix")
    else
      lib.hasSuffix ".nix" name;

  packagesIn =
    callPackage: dir:
    lib.mapAttrs' (name: _: {
      name = lib.removeSuffix ".nix" name;
      value = callPackage (dir + "/${name}") { };
    }) (lib.filterAttrs (isPackage dir) (builtins.readDir dir));

  hasPatches = name: builtins.pathExists (packagesDir + "/${name}/patches");

  folders = lib.filterAttrs (name: type: type == "directory" && !isPackage packagesDir name type) (
    builtins.readDir packagesDir
  );

  packageSets = lib.filterAttrs (name: _: !hasPatches name) folders;

  patchedPackages = lib.filterAttrs (name: _: hasPatches name) folders;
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
    in
    builtins.mapAttrs warnOutdated (packagesIn final.callPackage packagesDir)
    // lib.mapAttrs (
      name: _:
      let
        dir = packagesDir + "/${name}";
      in
      if prev ? ${name} then
        prev.${name}.overrideScope (sfinal: _: packagesIn sfinal.callPackage dir)
      else
        packagesIn final.callPackage dir
    ) packageSets;

  # Patches to packages
  patches =
    _final: prev:
    builtins.mapAttrs (
      name: _:
      prev.${name}.overrideAttrs (old: {
        patches =
          (old.patches or [ ])
          ++ map (file: packagesDir + "/${name}/patches/${file}") (
            builtins.attrNames (builtins.readDir (packagesDir + "/${name}/patches"))
          );
      })
    ) patchedPackages;

  # Unstable nixpkgs
  unstable-packages = final: _prev: {
    unstable = import inputs.nixpkgs-unstable {
      system = final.system;
      config.allowUnfree = true;
    };
  };
}
