{
  inputs,
  lib,
  ...
}:
let
  sharedSettings =
    { config, ... }:
    let
      user = config.users.primaryUser;
    in
    {
      options.secretPresets = lib.mkOption {
        type = lib.types.attrsOf (lib.types.attrsOf lib.types.str);
        readOnly = true;
        default = {
          # Read only by root: system services and activation
          rootOnly = {
            owner = "root";
            mode = "0400";
          };
          # Read by the user: services that run as the user, and the user
          userReadable = {
            owner = user;
            mode = "0400";
          };
        };
        description = "Ownership and mode presets for sops secrets.";
      };

      config = {
        sops = {
          defaultSopsFile = "${inputs.secrets}/${config.networking.hostName}.yaml";
          age = {
            keyFile = "/var/lib/sops-nix/key.txt";
            # Only the key above, not keys derived from the SSH host keys
            sshKeyPaths = [ ];
          };
          gnupg.sshKeyPaths = [ ];
        };
      };
    };
in
{
  flake.modules.nixos.secrets = {
    imports = [
      inputs.sops-nix.nixosModules.sops
      sharedSettings
    ];
  };

  flake.modules.darwin.secrets = {
    imports = [
      inputs.sops-nix.darwinModules.sops
      sharedSettings
    ];
  };
}
