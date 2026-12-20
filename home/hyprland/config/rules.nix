let
  # One rule per matcher, all with the same effects.
  forClasses = effects: map (class: { match.class = "^(${class})$"; } // effects);
  forTitles = effects: map (title: { match.title = title; } // effects);
in
{
  wayland.windowManager.hyprland.settings = {
    window_rule =
      forClasses { dim_around = true; } [
        "gcr-prompter"
        "polkit-gnome-authentication-agent-1"
        "xdg-desktop-portal-gtk"
      ]
      ++ forClasses { float = true; } [
        "blueman-manager"
        "com.saivert.pwvucontrol"
        # DMS settings and other DMS windows; DMS cannot add this rule itself
        # because this config is generated read-only.
        "com.danklinux.dms"
        "io.bassi.Amberol"
        "io.github.celluloid_player.Celluloid"
        "mpv"
        "nm-applet"
        "nm-connection-editor"
        "org.gnome.Calculator"
        "org.gnome.Loupe"
        "thunar"
        "xdg-desktop-portal-gtk"
      ]
      ++ forTitles { float = true; } [
        "^(File Upload)(.*)$"
        "^(Library)(.*)$"
        "^(Open File)(.*)$"
        "^(Open Folder)(.*)$"
        "^(Save As)(.*)$"
        "^(Select a File)(.*)$"
      ]
      ++ [
        { match.class = "^(spotify)$"; workspace = "name:Music"; }

        {
          match.title = "^([Pp]icture[-s]?[Ii]n[-s]?[Pp]icture)(.*)$";
          float = true;
          pin = true;
        }

        # Inhibit idle while any window is fullscreen (video, games).
        { match.class = ".*"; idle_inhibit = "fullscreen"; }

        { match.class = ".*"; suppress_event = "maximize"; }

        # No border or rounding when a tiled window is alone on its workspace.
        {
          match = { float = false; workspace = "w[tv1]"; };
          border_size = 0;
          rounding = 0;
        }
        {
          match = { float = false; workspace = "f[1]"; };
          border_size = 0;
          rounding = 0;
        }
      ];

    workspace_rule = [
      { workspace = "w[tv1]"; gaps_out = 0; gaps_in = 0; }
      { workspace = "f[1]"; gaps_out = 0; gaps_in = 0; }
      { workspace = "name:Music"; persistent = true; }
    ];
  };
}
