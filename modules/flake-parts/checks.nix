{
  lib,
  self,
  ...
}:
{
  perSystem =
    { system, ... }:
    {
      # Make `nix flake check` also evaluate `darwinConfigurations`
      checks = lib.mapAttrs (_: darwin: darwin.system) (
        lib.filterAttrs (
          _: darwinConfig: darwinConfig.config.nixpkgs.hostPlatform.system == system
        ) self.darwinConfigurations
      );
    };
}
