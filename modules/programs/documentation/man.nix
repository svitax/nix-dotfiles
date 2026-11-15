{
  ...
}:
{
  flake.modules.nixos.man =
    { pkgs, ... }:
    {
      documentation.man.cache.enable = true;
      environment.systemPackages = with pkgs; [
        man-pages
        man-pages-posix
      ];
    };
}
