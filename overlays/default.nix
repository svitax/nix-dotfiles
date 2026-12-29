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

  hasPatches = dir: builtins.pathExists (dir + "/patches");

  withPatches =
    dir: pkg:
    if hasPatches dir then
      let
        patches = map (file: dir + "/patches/${file}") (
          builtins.attrNames (builtins.readDir (dir + "/patches"))
        );
      in
      pkg.overrideAttrs (
        old:
        {
          patches = (old.patches or [ ]) ++ patches;
        }
        // lib.optionalAttrs (old ? npmDeps) {
          npmDeps = old.npmDeps.overrideAttrs (deps: {
            patches = (deps.patches or [ ]) ++ patches;
          });
        }
      )
    else
      pkg;

  packagesIn =
    callPackage: dir:
    lib.mapAttrs' (name: _: {
      name = lib.removeSuffix ".nix" name;
      value = withPatches (dir + "/${name}") (callPackage (dir + "/${name}") { });
    }) (lib.filterAttrs (isPackage dir) (builtins.readDir dir));

  folders = lib.filterAttrs (name: type: type == "directory" && !isPackage packagesDir name type) (
    builtins.readDir packagesDir
  );

  packageSets = lib.filterAttrs (name: _: !hasPatches (packagesDir + "/${name}")) folders;

  patchedPackages = lib.filterAttrs (name: _: hasPatches (packagesDir + "/${name}")) folders;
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
    builtins.mapAttrs (name: _: withPatches (packagesDir + "/${name}") prev.${name}) patchedPackages;

  # Unstable nixpkgs
  unstable-packages = final: _prev: {
    unstable = import inputs.nixpkgs-unstable {
      system = final.system;
      config.allowUnfree = true;
    };
  };
}
