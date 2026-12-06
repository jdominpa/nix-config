{ config, lib, ... }:
let
  inherit (config.user) username homeDirectory;

  xdgVariables = {
    XDG_CACHE_HOME = "$HOME/.cache";
    XDG_CONFIG_HOME = "$HOME/.config";
    XDG_DATA_HOME = "$HOME/.local/share";
    XDG_STATE_HOME = "$HOME/.local/state";
  };

  # Removes links of the previous run's manifest that are gone from it and still
  # point to where the run put them. Then links the `path<TAB>target` lines of a
  # manifest. Exits with non-zero code if a file is in the way.
  linkScript =
    pkgs:
    pkgs.writeShellApplication {
      name = "home-files";
      runtimeInputs = [
        pkgs.coreutils
        pkgs.gnugrep
      ];
      text = ''
        manifest=$1
        previous=$2
        failed=0

        if [[ -f $previous ]]; then
          while IFS=$'\t' read -r path target; do
            if ! grep -qxF "$path"$'\t'"$target" "$manifest" &&
              [[ $(readlink "$path") == "$target" ]]; then
              rm "$path"
              echo "removed $path"
            fi
          done <"$previous"
        fi

        while IFS=$'\t' read -r path target; do
          current=$(readlink "$path") || current=
          if [[ $current == "$target" ]]; then
            continue
          fi
          if [[ -e $path || -L $path ]] && [[ $current != /nix/store/* ]]; then
            echo "$path is in the way, skipping..." >&2
            failed=1
            continue
          fi
          mkdir -p "$(dirname "$path")"
          ln -sfn "$target" "$path"
          echo "linked $path"
        done <"$manifest"

        install -Dm644 "$manifest" "$previous"
        exit "$failed"
      '';
    };

  # Options and manifest
  common =
    home:
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      cfg = config.home;
      fileType = lib.types.attrsOf (
        lib.types.submodule (
          { name, config, ... }:
          {
            options = {
              text = lib.mkOption {
                type = lib.types.nullOr lib.types.lines;
                default = null;
                description = "Content of the file.";
              };
              source = lib.mkOption {
                type = lib.types.nullOr lib.types.path;
                default = null;
                description = "File to link to. Set from `text` when that is given.";
              };
            };
            config.source = lib.mkIf (config.text != null) (
              pkgs.writeText (lib.strings.sanitizeDerivationName (baseNameOf name)) config.text
            );
          }
        )
      );
      links =
        lib.mapAttrs' (path: file: lib.nameValuePair "${home}/${path}" file.source) cfg.file
        // lib.mapAttrs' (
          path: file: lib.nameValuePair "${home}/.config/${path}" file.source
        ) cfg.configFile;
    in
    {
      options.home = {
        file = lib.mkOption {
          type = fileType;
          default = { };
          description = "Files to link into the home directory, by path relative to it.";
        };
        configFile = lib.mkOption {
          type = fileType;
          default = { };
          description = "Files to link into `~/.config`, by path relative to it.";
        };
        manifest = lib.mkOption {
          type = lib.types.package;
          readOnly = true;
          internal = true;
          description = "The `path<TAB>target` lines of the files to link.";
        };
      };

      config = {
        assertions = lib.mapAttrsToList (path: target: {
          assertion = target != null;
          message = "home: ${path} needs `text` or `source`";
        }) links;

        home.manifest = pkgs.writeText "home-files" (
          lib.concatLines (lib.mapAttrsToList (path: target: "${path}\t${target}") links)
        );
      };
    };

  # Links the files of a manifest when run as the user. Quoted for the shell
  # and systemd's `ExecStart` in case the home directory has a space.
  linkCommand =
    pkgs: home: manifest:
    lib.escapeShellArgs [
      "${linkScript pkgs}/bin/home-files"
      manifest
      "${home}/.local/state/home-files/manifest"
    ];
in
{
  flake.modules.nixos.home =
    { config, pkgs, ... }:
    {
      imports = [ (common homeDirectory.linux) ];

      environment.sessionVariables = xdgVariables;

      # Runs at boot, and again on a switch whenever the list of files changes,
      # since the manifest is part of the command. A file in the way fails the
      # unit.
      systemd.services.home-files = {
        description = "Link home.* files into $HOME";
        wantedBy = [ "multi-user.target" ];
        unitConfig.RequiresMountsFor = homeDirectory.linux;
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          User = username;
          ExecStart = linkCommand pkgs homeDirectory.linux config.home.manifest;
        };
      };
    };

  flake.modules.darwin.home =
    { config, pkgs, ... }:
    {
      imports = [ (common homeDirectory.darwin) ];

      environment.variables = xdgVariables;

      # A file in the way only warns, since a failure here would stop the
      # activation halfway.
      system.activationScripts.postActivation.text = ''
        echo "linking files into the home directory..." >&2
        /usr/bin/sudo -H -u ${username} -- ${linkCommand pkgs homeDirectory.darwin config.home.manifest} ||
          echo "warning: some files were not linked into the home directory" >&2
      '';
    };
}
