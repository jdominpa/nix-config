let
  sharedSettings =
    { config, ... }:
    {
      wrappers.nh.flake = "${config.users.users.${config.users.primaryUser}.home}/dev/nix-config";
      programs.nh = {
        enable = true;
        package = config.wrappers.nh.wrapper;
        clean = {
          enable = true;
          extraArgs = "--keep 5 --keep-since 7d";
        };
      };
    };
in
{
  flake.wrappers.nh =
    { wlib, ... }:
    {
      imports = [ wlib.wrapperModules.nh ];
      ask = true;
      # Use unicode icons in nh's output
      envDefault.NERD_FONTS = "0";
    };

  flake.modules.nixos.nh = {
    imports = [ sharedSettings ];
    programs.nh.clean.dates = "weekly";
  };

  flake.modules.darwin.nh = {
    imports = [ sharedSettings ];
    programs.nh.clean.interval = [
      {
        Weekday = 1;
        Hour = 10;
        Minute = 0;
      }
    ];
  };
}
