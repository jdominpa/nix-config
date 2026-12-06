{
  flake.modules.nixos.bitwarden = { pkgs, ... }: {
    environment = {
      systemPackages = [ pkgs.bitwarden-desktop ];
      sessionVariables.SSH_AUTH_SOCK = "$HOME/.bitwarden-ssh-agent.sock";
    };
  };

  flake.modules.darwin.bitwarden = { config, ... }: {
    assertions = [
      {
        assertion = config.homebrew.enable;
        message = "bitwarden module requires homebrew on darwin";
      }
    ];

    homebrew.masApps = {
      Bitwarden = 1352778147;
    };
    environment.variables.SSH_AUTH_SOCK = "$HOME/Library/Containers/com.bitwarden.desktop/Data/.bitwarden-ssh-agent.sock";
  };
}
