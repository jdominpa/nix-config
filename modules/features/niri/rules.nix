{
  flake.wrappers.niri.settings = {
    window-rules = [
      {
        matches = [ { app-id = "^bitwarden$"; } ];
        block-out-from = "screen-capture";
      }
      {
        matches = [
          {
            app-id = "^emacs$";
          }
          {
            app-id = "^brave-browser$";
          }
          {
            app-id = "^steam$";
            title = "^Steam$";
          }
        ];
        open-maximized = true;
      }
      {
        matches = [
          { app-id = "xdg-desktop-portal-gtk"; }
          { app-id = "^dev\\.noctalia\\.luciole-chooser$"; }
        ];
        open-floating = true;
        default-column-width.proportion = 0.7;
        default-window-height.proportion = 0.8;
      }
      {
        matches = [
          { app-id = "^dev\\.noctalia\\.luciole$"; }
        ];
        open-floating = true;
        default-column-width.proportion = 0.6;
        default-window-height.proportion = 0.75;
      }
      {
        matches = [
          { app-id = "^dev\\.noctalia\\.Noctalia$"; }
        ];
        open-floating = true;
        default-column-width.fixed = 1080;
        default-window-height.fixed = 920;
      }
      {
        matches = [
          {
            app-id = "^steam$";
            title = "^Friends List$";
          }
          {
            app-id = "^steam$";
            title = "^Steam Settings$";
          }
        ];
        open-floating = true;
      }
      {
        matches = [
          {
            app-id = "^gimp";
            title = "^GIMP Startup$";
          }
        ];
        open-focused = false;
      }
    ];
    layer-rules = [
      # Rule for overview mode with noctalia
      {
        matches = [ { namespace = "^noctalia-wallpaper"; } ];
        place-within-backdrop = true;
      }
      {
        matches = [ { namespace = "^swaync-notification-window$"; } ];
        block-out-from = "screencast";
      }
    ];
  };
}
