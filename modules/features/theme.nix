{ lib, ... }:
let
  package = lib.mkOption {
    type = lib.types.functionTo lib.types.package;
    example = lib.literalExpression "pkgs: pkgs.bibata-cursors";
    description = "Function from `pkgs` to the package that provides it.";
  };
  mkFont = description: {
    name = lib.mkOption {
      type = lib.types.str;
      example = "Aporetic Sans";
      description = "${description} font family.";
    };
    inherit package;
  };
in
{
  options.theme = {
    cursor = {
      name = lib.mkOption {
        type = lib.types.str;
        example = "Bibata-Modern-Ice";
        description = "Cursor theme name.";
      };
      size = lib.mkOption {
        type = lib.types.ints.positive;
        example = 24;
        description = "Cursor size in pixels.";
      };
      inherit package;
    };
    fonts = {
      serif = mkFont "Serif";
      sansSerif = mkFont "Sans-serif";
      monospace = mkFont "Monospace";
    };
  };

  config.theme = {
    cursor = {
      name = "Bibata-Modern-Ice";
      size = 24;
      package = pkgs: pkgs.bibata-cursors;
    };
    fonts = {
      serif = {
        name = "Aporetic Serif";
        package = pkgs: pkgs.aporetic;
      };
      sansSerif = {
        name = "Aporetic Sans";
        package = pkgs: pkgs.aporetic;
      };
      monospace = {
        name = "Aporetic Sans Mono";
        package = pkgs: pkgs.aporetic;
      };
    };
  };
}
