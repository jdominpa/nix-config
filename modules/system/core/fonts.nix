{ config, lib, ... }:
let
  inherit (config.theme) fonts;
  fontsPkgs =
    { pkgs, ... }:
    {
      fonts.packages =
        lib.unique (map (font: font.package pkgs) (lib.attrValues fonts))
        ++ (with pkgs; [
          noto-fonts
          noto-fonts-cjk-sans
          noto-fonts-cjk-serif
          noto-fonts-color-emoji
        ]);
    };
in
{
  flake.modules.nixos.fonts = {
    imports = [ fontsPkgs ];
    fonts.fontconfig.defaultFonts = {
      serif = [ fonts.serif.name ];
      sansSerif = [ fonts.sansSerif.name ];
      monospace = [ fonts.monospace.name ];
      emoji = [ "Noto Color Emoji" ];
    };
  };

  flake.modules.darwin.fonts = {
    imports = [ fontsPkgs ];
  };
}
