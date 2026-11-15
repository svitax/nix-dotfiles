{
  ...
}:
{
  flake.modules.nixos.dictd =
    { pkgs, ... }:
    {
      environment.systemPackages = [ pkgs.dict ];
      services.dictd = {
        enable = true;
        DBs = with pkgs; [ dict-gcide ];
      };
    };
}
