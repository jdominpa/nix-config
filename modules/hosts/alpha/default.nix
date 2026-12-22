{
  inputs,
  self,
  ...
}:
let
  hostName = "alpha";
in
{
  flake.nixosConfigurations.${hostName} = inputs.nixpkgs.lib.nixosSystem {
    system = "x86_64-linux";
    modules = [ self.modules.nixos.${hostName} ];
  };

  flake.modules.nixos.${hostName} =
    { config, pkgs, ... }:
    let
      inherit (config.users.users.${config.users.primaryUser}) home;
    in
    {
      imports = [
        ./_hardware.nix
        inputs.nixos-hardware.nixosModules.common-cpu-intel
        inputs.nixos-hardware.nixosModules.common-pc-ssd
      ]
      ++ (with self.modules.nixos; [
        bitwarden
        brave
        cli-tools
        desktop
        discord
        emacs
        git
        jdominpa
        kitty
        latex
        restic
        syncthing
        steam
        zsh
      ]);

      users.primaryUser = "jdominpa";

      # Niri monitor setup
      wrappers.niri.settings.outputs = {
        "DP-1" = {
          mode = "1920x1080@143.855";
          position = _: {
            props = {
              x = 2560;
              y = 180;
            };
          };
          scale = 1.0;
          variable-refresh-rate = _: { };
        };
        "DP-2" = {
          focus-at-startup = _: { };
          mode = "2560x1440@240.001";
          position = _: {
            props = {
              x = 0;
              y = 0;
            };
          };
          scale = 1.0;
          variable-refresh-rate = _: { };
        };
      };

      boot.loader = {
        efi.canTouchEfiVariables = true;
        systemd-boot = {
          # Don't keep too many generations
          configurationLimit = 10;
        };
      };

      environment.systemPackages = with pkgs; [
        headsetcontrol # Control logitech headset
        piper # Control logitech mice
      ];

      # Nvidia drivers settings
      hardware = {
        graphics.enable = true;
        nvidia = {
          open = true;
          modesetting.enable = true;
        };
      };

      programs.coolercontrol.enable = true;

      services.syncthing.settings = {
        devices = {
          beta.id = "L7XZTU5-7OKWFMG-WCPA6A7-BK6GBGD-AQWIPPH-SM4CCQF-NQ4FS3J-QAEL5AL";
          lambda.id = "C4PWHQV-5E323XO-5FTGEEF-Z54Q2DY-PH4FQQD-JTXINW5-JNRAJJP-BRUISQJ";
        };
        folders = {
          Documents = {
            path = "${home}/${config.userDirs.dirs.documents}";
            versioning = {
              type = "staggered";
              params.maxAge = "2592000"; # 30 days, in seconds
            };
            devices = [
              "beta"
              "lambda"
            ];
          };
          Pictures = {
            path = "${home}/${config.userDirs.dirs.pictures}";
            versioning = {
              type = "trashcan";
              params.cleanoutDays = "30";
            };
            devices = [
              "beta"
              "lambda"
            ];
          };
          seedvault = {
            path = "${home}/GrapheneOS/seedvault";
            type = "receiveonly";
            devices = [ "lambda" ];
          };
          app-backups = {
            path = "${home}/GrapheneOS/app-backups";
            type = "receiveonly";
            devices = [ "lambda" ];
          };
        };
      };

      networking = {
        inherit hostName;
        networkmanager = {
          enable = true;
          wifi.powersave = false;
        };
      };

      services = {
        xserver = {
          videoDrivers = [ "nvidia" ];
          # Configure keymap in X11
          xkb = {
            layout = "us,us";
            options = "grp:shift_caps_toggle";
            variant = ",intl";
          };
        };
        # Needed for piper
        ratbagd.enable = true;
      };

      # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
      system.stateVersion = "24.05";
    };
}
