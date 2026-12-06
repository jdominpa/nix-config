# users.nix -- extra options for `users.users`, and the primary user
#
# All users are declared as modules in `modules/users/` using the existing
# option `users.users`, and each host imports the users it needs. This module
# adds any missing user options and the host's primary user (who gets the admin
# groups).
{ lib, ... }:
let
  userOptions = {
    options.users = {
      primaryUser = lib.mkOption {
        type = lib.types.str;
        example = "alice";
        description = ''
          Admin user of the host, and the user of the services that serve one
          person (syncthing, restic, the sops key, autologin, SSH logins).
        '';
      };
      users = lib.mkOption {
        type = lib.types.attrsOf (
          lib.types.submodule {
            options = {
              email = lib.mkOption {
                type = lib.types.nullOr lib.types.str;
                default = null;
                example = "alice@example.com";
                description = "Email address of the user.";
              };
              signingKey = lib.mkOption {
                type = lib.types.nullOr lib.types.str;
                default = null;
                description = "Public SSH key of the user used to sign git commits.";
              };
            };
          }
        );
      };
    };
  };
in
{
  flake.modules.nixos.users =
    { config, ... }:
    {
      imports = [ userOptions ];
      users.users.${config.users.primaryUser}.extraGroups = [
        "networkmanager"
        "wheel"
      ];
    };

  flake.modules.darwin.users =
    { config, ... }:
    {
      imports = [ userOptions ];
      system.primaryUser = config.users.primaryUser;
    };
}
