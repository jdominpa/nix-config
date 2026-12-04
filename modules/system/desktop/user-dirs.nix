{
  config,
  ...
}:
let
  home = config.user.homeDirectory.linux;
in
{
  flake.modules.nixos.user-dirs =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      options.userDirs = {
        dirs = lib.mkOption {
          type = lib.types.attrsOf lib.types.str;
          default = {
            desktop = "${home}/Desktop";
            documents = "${home}/Documents";
            download = "${home}/Downloads";
            pictures = "${home}/Pictures";
          };
          description = "Attribute set which defines the XDG user directories.";
        };

        file = lib.mkOption {
          type = lib.types.package;
          readOnly = true;
          default = pkgs.writeText "user-dirs.dirs" (
            lib.concatLines (
              lib.mapAttrsToList (name: path: ''XDG_${lib.toUpper name}_DIR="${path}"'') config.userDirs.dirs
            )
          );
          description = "The `user-dirs.dirs` file.";
        };
      };

      config.systemd.tmpfiles.rules = [
        "L+ ${home}/.config/user-dirs.dirs - - - - ${config.userDirs.file}"
      ];
    };
}
