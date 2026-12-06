{
  inputs,
  lib,
  ...
}:
let
  # Each host decrypts its own file of the private `secrets` input with the one
  # personal age key, kept in the primary user's home where the `sops` CLI looks
  # for it by default on each platform.
  sharedSettings =
    keyFileInHome:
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
            keyFile = "${config.users.users.${user}.home}/${keyFileInHome}";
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
      (sharedSettings ".config/sops/age/keys.txt")
    ];
    fileSystems."/home".neededForBoot = true;
  };

  flake.modules.darwin.secrets = {
    imports = [
      inputs.sops-nix.darwinModules.sops
      (sharedSettings "Library/Application Support/sops/age/keys.txt")
    ];
  };
}
