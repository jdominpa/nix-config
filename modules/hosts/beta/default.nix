{
  inputs,
  self,
  ...
}:
let
  hostName = "beta";
  system = "aarch64-darwin";
in
{
  flake.darwinConfigurations.${hostName} = inputs.nix-darwin.lib.darwinSystem {
    inherit system;
    modules = [
      { nixpkgs.hostPlatform = inputs.nixpkgs.lib.mkDefault system; }
      self.modules.darwin.${hostName}
    ];
  };

  flake.modules.darwin.beta = {
    imports = with self.modules.darwin; [
      bitwarden
      brave
      cli-tools
      desktop
      emacs
      git
      jdominpa
      kanata
      kitty
      latex
      restic
      syncthing
      zsh
    ];

    users.primaryUser = "jdominpa";

    networking = {
      inherit hostName;
      computerName = hostName;
    };
    system.defaults.smb.NetBIOSName = hostName;

    # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
    system.stateVersion = 6;
  };
}
