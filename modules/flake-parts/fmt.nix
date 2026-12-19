{
  inputs,
  ...
}:
{
  imports = [
    inputs.git-hooks.flakeModule
    inputs.treefmt-nix.flakeModule
  ];

  perSystem =
    { config, ... }:
    {
      treefmt = {
        projectRootFile = "flake.nix";
        programs = {
          deadnix.enable = true;
          nixfmt.enable = true;
          statix.enable = true;
          shfmt = {
            enable = true;
            # Spaces instead of tabs (shfmt's default)
            indent_size = 4;
          };
          just.enable = true;
          mdformat = {
            enable = true;
            # Tables and other GitHub-flavoured Markdown extensions
            plugins = ps: [ ps.mdformat-gfm ];
            settings = {
              wrap = 80;
              # Number ordered lists 1, 2, 3 rather than 1, 1, 1
              number = true;
            };
          };
        };
        settings = {
          excludes = [
            "*.el"
            "*.eld"
          ];
          on-unmatched = "warn";
        };
      };

      pre-commit.settings.hooks.treefmt.enable = true;
      devShells.default = config.pre-commit.devShell;
    };
}
