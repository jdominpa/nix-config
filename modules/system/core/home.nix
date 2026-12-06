{ lib, ... }:
let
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

  # Options, and a manifest for every user the predicate `hasHome` accepts, with
  # the files of the host and the user's own.
  homeModule =
    hasHome:
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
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
      usersWithHome = lib.filterAttrs (_: hasHome) config.users.users;
      linksOf =
        user:
        lib.mapAttrs' (path: file: lib.nameValuePair "${user.home}/${path}" file.source) (
          # The user's own files win over the host's
          config.home.files // user.files
        );
    in
    {
      options = {
        home = {
          files = lib.mkOption {
            type = fileType;
            default = { };
            description = "Files to link into the home directory of every user, by path relative to it.";
          };
          manifests = lib.mkOption {
            type = lib.types.attrsOf lib.types.package;
            readOnly = true;
            internal = true;
            description = ''
              Attribute set of manifests, one for each user with a home
              directory. Each manifest is a file composed of `path<TAB>target`
              lines indicating the files to link for that user.
            '';
          };
        };
        users.users = lib.mkOption {
          type = lib.types.attrsOf (
            lib.types.submodule {
              options.files = lib.mkOption {
                type = fileType;
                default = { };
                description = "Files to link into this user's home directory, by path relative to it, besides `home.files`.";
              };
            }
          );
        };
      };

      config = {
        assertions = lib.concatLists (
          lib.mapAttrsToList (
            name: user:
            lib.mapAttrsToList (path: target: {
              assertion = target != null;
              message = "home: ${path} of ${name} needs `text` or `source`";
            }) (linksOf user)
          ) usersWithHome
        );

        home.manifests = lib.mapAttrs (
          name: user:
          pkgs.writeText "home-files-${name}" (
            lib.concatLines (lib.mapAttrsToList (path: target: "${path}\t${target}") (linksOf user))
          )
        ) usersWithHome;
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
      imports = [ (homeModule (user: user.isNormalUser)) ];

      environment.sessionVariables = xdgVariables;

      # One unit per user. Runs at boot, and again on a switch whenever the list
      # of files changes, since the manifest is part of the command. A file in
      # the way fails the unit.
      systemd.services = lib.mapAttrs' (
        name: manifest:
        let
          inherit (config.users.users.${name}) home;
        in
        lib.nameValuePair "home-files-${name}" {
          description = "Link the home files of ${name}";
          wantedBy = [ "multi-user.target" ];
          unitConfig.RequiresMountsFor = home;
          serviceConfig = {
            Type = "oneshot";
            RemainAfterExit = true;
            User = name;
            ExecStart = linkCommand pkgs home manifest;
          };
        }
      ) config.home.manifests;
    };

  flake.modules.darwin.home =
    { config, pkgs, ... }:
    {
      # macOS has no flag for the accounts of people, but only theirs live in
      # /Users. Service and build users have no home or one elsewhere.
      imports = [ (homeModule (user: user.home != null && lib.hasPrefix "/Users/" user.home)) ];

      environment.variables = xdgVariables;

      # A file in the way only warns, since a failure here would stop the
      # activation halfway.
      system.activationScripts.postActivation.text = lib.concatLines (
        lib.mapAttrsToList (name: manifest: ''
          echo "linking files into the home directory of ${name}..." >&2
          /usr/bin/sudo -H -u ${lib.escapeShellArg name} -- ${
            linkCommand pkgs config.users.users.${name}.home manifest
          } ||
            echo "warning: some files were not linked into the home directory of ${name}" >&2
        '') config.home.manifests
      );
    };
}
