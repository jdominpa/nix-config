{
  config,
  ...
}:
let
  inherit (config.user) username homeDirectory;
in
{
  flake.modules.nixos.syncthing = {
    services.syncthing = {
      enable = true;
      user = username;
      group = "users";
      configDir = "${homeDirectory.linux}/.config/syncthing";
      dataDir = homeDirectory.linux;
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
