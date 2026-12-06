{ lib, ... }:
let
  name = "jdominpa";
  sharedUserSettings =
    { config, ... }:
    {
      users.users.${name} = {
        # Not a default since NixOS already sets the shell with `mkDefault`. A
        # host overrides it with `mkForce`.
        shell = config.wrappers.zsh.wrapper;
      }
      # Defaults, so that a host can override them with a plain assignment
      // lib.mapAttrs (_: lib.mkDefault) {
        description = "Joan Domingo Pasarin";
        email = "work@jdompas.com";
        signingKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIGebTck6crA64QvOnpPVBHgB7nzIX18+FU9nANAaE2W4";
      };
    };
in
{
  flake.modules.nixos.${name} = {
    imports = [ sharedUserSettings ];
    users.users.${name}.isNormalUser = true;
  };

  flake.modules.darwin.${name} = {
    imports = [ sharedUserSettings ];
    users.users.${name} = {
      isHidden = false;
      home = "/Users/${name}";
    };
  };
}
