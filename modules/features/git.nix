{
  lib,
  ...
}:
let
  module = {
    config.wrappers.git.enable = true;
    # Each user's identity is linked into their home and not built into the
    # wrapper so that one wrapper serves every user.
    options.users.users = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule (
          { config, ... }:
          {
            config.files.".config/git/identity" = lib.mkIf (config.email != null) {
              text = lib.generators.toGitINI (
                {
                  user = lib.filterAttrs (_: value: value != null && value != "") {
                    name = config.description;
                    inherit (config) email;
                    signingkey = config.signingKey;
                  };
                }
                // lib.optionalAttrs (config.signingKey != null) { commit.gpgSign = true; }
              );
            };
          }
        )
      );
    };
  };
in
{
  flake.wrappers.git =
    { wlib, ... }:
    {
      imports = [ wlib.wrapperModules.git ];
      settings = {
        commit.verbose = true;
        init.defaultBranch = "main";
        gpg.format = "ssh";
        # Automatically track remote branch
        push.autoSetupRemote = true;
        # Check every object received by fetch, clone and push, so malformed
        # objects (an attack vector against git itself) are refused. For an old
        # repository with broken history use:
        # `git -c transfer.fsckObjects=false clone ...`
        transfer.fsckObjects = true;
        core.editor = "emacsclient -r";
        # GIT_CONFIG_GLOBAL replaces ~/.gitconfig entirely and it is read-only.
        # This keeps an option for per-machine settings
        include.path = [
          "~/.config/git/identity"
          "~/.config/git/config.local"
        ];
      };
    };

  flake.modules.nixos.git = module;

  flake.modules.darwin.git = module;
}
