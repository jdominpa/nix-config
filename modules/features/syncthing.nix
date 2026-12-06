{
  flake.modules.nixos.syncthing =
    { config, ... }:
    let
      user = config.users.primaryUser;
      inherit (config.users.users.${user}) home;
    in
    {
      services.syncthing = {
        enable = true;
        inherit user;
        group = "users";
        configDir = "${home}/.config/syncthing";
        dataDir = home;
        openDefaultPorts = true;
        overrideDevices = true;
        overrideFolders = true;
        settings.options = {
          natEnabled = false;
          urAccepted = -1;
          crashReportingEnabled = false;
        };
      };
    };

  flake.modules.darwin.syncthing = { config, ... }: {
    assertions = [
      {
        assertion = config.homebrew.enable;
        message = "syncthing module requires homebrew on darwin";
      }
    ];

    homebrew.casks = [ "syncthing-app" ];
  };
}
