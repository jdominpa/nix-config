{
  flake.modules.nixos.login-manager =
    { config, ... }:
    {
      services = {
        displayManager.noctalia-greeter.enable = true;
        greetd.settings.initial_session = {
          user = config.users.primaryUser;
          command = "niri-session";
        };
      };
    };
}
