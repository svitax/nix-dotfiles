{
  ...
}:
{
  flake.modules.darwin.homebrew = {
    homebrew = {
      enable = true;
      enableBashIntegration = true;
      taps = [
        "penso/tap"
      ];
      casks = [
        "penso/tap/herdr-gpui"
        "zotero"
      ];
    };
  };
}
