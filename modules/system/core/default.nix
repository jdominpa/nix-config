{
  self,
  ...
}:
{
  flake.modules.nixos.core = {
    imports = with self.modules.nixos; [
      bluetooth
      chrony
      fonts
      hardening
      home
      locale
      nix
      pipewire
      power-profiles
      secrets
      secure-boot
      ssh
      users
    ];
  };

  flake.modules.darwin.core = {
    imports = with self.modules.darwin; [
      fonts
      hardening
      home
      homebrew
      locale
      nix
      power-profiles
      secrets
      ssh
      users
    ];
  };
}
