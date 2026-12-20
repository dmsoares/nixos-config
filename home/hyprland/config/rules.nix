{
  wayland.windowManager.hyprland.settings = {
    windowrule = [
      "match:class ^(gcr-prompter)$, dim_around true"
      "match:class ^(polkit-gnome-authentication-agent-1)$, dim_around true"
      "match:class ^(xdg-desktop-portal-gtk)$, dim_around true"

      "match:class ^(blueman-manager)$, float true"
      "match:class ^(com.saivert.pwvucontrol)$, float true"
      # DMS settings and other DMS windows; DMS cannot add this rule itself
      # because this config is generated read-only.
      "match:class ^(com.danklinux.dms)$, float true"
      "match:class ^(io.bassi.Amberol)$, float true"
      "match:class ^(io.github.celluloid_player.Celluloid)$, float true"
      "match:class ^(mpv)$, float true"
      "match:class ^(nm-applet)$, float true"
      "match:class ^(nm-connection-editor)$, float true"
      "match:class ^(org.gnome.Calculator)$, float true"
      "match:class ^(org.gnome.Loupe)$, float true"
      "match:class ^(thunar)$, float true"
      "match:class ^(xdg-desktop-portal-gtk)$, float true"
      "match:class ^(spotify)$, workspace name:Music"

      "match:title ^(File Upload)(.*)$, float true"
      "match:title ^(Library)(.*)$, float true"
      "match:title ^(Open File)(.*)$, float true"
      "match:title ^(Open Folder)(.*)$, float true"
      "match:title ^(Save As)(.*)$, float true"
      "match:title ^(Select a File)(.*)$, float true"

      "match:title ^([Pp]icture[-s]?[Ii]n[-s]?[Pp]icture)(.*)$, float true, pin true"

      "match:class ^(.*)$, idle_inhibit fullscreen"
      "match:title ^(.*)$, idle_inhibit fullscreen"
      "match:fullscreen true, idle_inhibit fullscreen"

      "match:class .*, suppress_event maximize"

      "match:float false, match:workspace w[tv1], border_size 0, rounding 0"
      "match:float false, match:workspace f[1], border_size 0, rounding 0"
    ];

    workspace = [
      "w[tv1], gapsout:0, gapsin:0"
      "f[1], gapsout:0, gapsin:0"
      "name:Music, persistent:true"
    ];
  };
}
