{
  ...
}:
{
  flake.modules.homeManager.starship =
    { ... }:
    {
      programs.starship = {
        enable = true;
        enableBashIntegration = true;
        settings = {
          character = {
            success_symbol = "[>](bold green)";
            error_symbol = "[>](bold red)";
          };
          add_newline = false;
          format = "$nix_shell$username$hostname$directory$character";
          right_format = "";
          nix_shell = {
            symbol = "❄";
            format = "[$symbol($name )]($style)";
          };
        };
      };
    };
}
