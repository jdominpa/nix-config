{
  config,
  inputs,
  ...
}:
let
  inherit (config.user) username;
in
{
  flake.modules.nixos.luciole =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      cfg = config.programs.luciole;
      toml = pkgs.formats.toml { };
    in
    {
      imports = [ inputs.luciole.nixosModules.default ];

      options.programs.luciole = {
        settings = lib.mkOption {
          inherit (toml) type;
          default = { };
          description = "Base TOML settings as an attribute set.";
        };
      };

      config = {
        programs.luciole = {
          enable = true;
          settings = {
            browser = {
              always_show_tab_bar = false;
              chooser_show_preview = true;
              chooser_view_mode = "miller";
              corner_radius_scale = 0;
              single_click_location_edit = true;
              view_mode = "miller";
            };
          };
        };
        services.dbus.packages = [ cfg.package ];
        xdg.portal = {
          extraPortals = [ cfg.package ];
          config.niri."org.freedesktop.impl.portal.FileChooser" = lib.mkForce [
            "luciole"
            "gtk"
          ];
        };
        # Luciole reads its config from `$XDG_CONFIG_HOME`
        systemd.user.tmpfiles.users.${username}.rules =
          lib.optional (cfg.settings != { })
            "L+ %h/.config/luciole/config.toml - - - - ${
              # Validated with `luciole config validate` at build time
              import "${inputs.luciole}/nix/config_file.nix" {
                inherit pkgs;
                inherit (cfg) package settings;
              }
            }";
      };
    };
}
