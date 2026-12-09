{
  inputs,
  self,
  withSystem,
  ...
}:
let
  sharedSettings = { config, ... }: {
    # Use the configured pkgs from perSystem
    nixpkgs.pkgs = withSystem config.nixpkgs.hostPlatform.system ({ pkgs, ... }: pkgs);
    nix = {
      # Use input's nixpkgs when running `nix run` or `nix shell`.
      registry.nixpkgs.flake = inputs.nixpkgs;
      settings = {
        experimental-features = [
          "nix-command"
          "flakes"
        ];
        use-xdg-base-directories = true;
      };
    };
  };
in
{
  flake.modules.nixos.nix = {
    imports = [
      sharedSettings
      self.modules.nixos.nh # automatic GC is handled by `nh`
    ];
    nix.settings = {
      auto-optimise-store = true;
      # Only wheel may talk to the nix daemon
      allowed-users = [ "@wheel" ];
    };
  };

  flake.modules.darwin.nix = {
    imports = [
      sharedSettings
      self.modules.darwin.nh # automatic GC is handled by `nh`, same as nixos
    ];
    nix.optimise = {
      automatic = true;
      interval = [
        {
          Weekday = 1;
          Hour = 10;
          Minute = 0;
        }
      ];
    };
  };

  perSystem =
    { system, ... }:
    let
      nixpkgsConfig.allowUnfree = true;
      nixpkgsOverlays = [ inputs.emacs-overlay.overlays.package ];
    in
    {
      _module.args.pkgs = import inputs.nixpkgs {
        inherit system;
        config = nixpkgsConfig;
        overlays = nixpkgsOverlays;
      };
    };
}
