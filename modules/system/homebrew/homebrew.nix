{
  ...
}:
{
  flake.modules.darwin.homebrew = {
    homebrew = {
      enable = true;
      enableBashIntegration = true;
      casks = [
        "ghostty"
      ];
    };
  };
}
