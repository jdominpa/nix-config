{
  flake.modules.nixos.discord =
    { pkgs, ... }:
    {
      # Vesktop only keeps its own configuration directory. The rest of the home
      # directory it sees is empty and gone when it exits; files reach it
      # through the file chooser.
      security.nixpak.apps.vesktop.configuration =
        { sloth, ... }:
        {
          app.package = pkgs.vesktop;
          flatpak.appId = "dev.vencord.Vesktop";
          portals = [
            "FileChooser"
            "Inhibit"
            "Notification"
            "OpenURI"
            "ScreenCast"
          ];
          dbus.policies = {
            "org.freedesktop.Notifications" = "talk";
            # Tray icon
            "org.kde.StatusNotifierWatcher" = "talk";
          };
          bubblewrap = {
            network = true;
            sockets = {
              pulse = true;
              # Needed for screen-share audio (WA-007). It also lets Vesktop
              # list and record other applications' streams and the camera.
              pipewire = true;
            };
            bind.rw = [
              (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/vesktop"))
              # Shader and font caches, rebuilt on every start otherwise
              [
                (sloth.mkdir (sloth.concat' sloth.xdgCacheHome "/vesktop"))
                (sloth.concat' sloth.homeDir "/.cache")
              ]
            ];
          };
        };
    };

  flake.modules.darwin.discord =
    { pkgs, ... }:
    {
      environment.systemPackages = [ pkgs.vesktop ];
    };
}
