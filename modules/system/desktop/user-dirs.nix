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
            desktop = "Desktop";
            documents = "Documents";
            download = "Downloads";
            pictures = "Pictures";
          };
          description = "The XDG user directories, by path relative to the home directory.";
        };

        # Relative to `$HOME` when read, so one file serves every user
        file = lib.mkOption {
          type = lib.types.package;
          readOnly = true;
          default = pkgs.writeText "user-dirs.dirs" (
            lib.concatLines (
              lib.mapAttrsToList (
                name: path: ''XDG_${lib.toUpper name}_DIR="$HOME/${path}"''
              ) config.userDirs.dirs
            )
          );
          description = "The `user-dirs.dirs` file.";
        };
      };

      config.home.files.".config/user-dirs.dirs".source = config.userDirs.file;
    };
}
