{ config, lib, ... }: {
  # Rendered by home-manager into hyprland.lua: each attribute becomes an
  # hl.<name>(...) call, one per list element; `_args` makes a multi-argument
  # call.  API reference: share/hypr/stubs/hl.meta.lua in the Hyprland package.
  wayland.windowManager.hyprland.settings = let
    inherit (config.theme.colorscheme) colors;
    pointer = config.home.pointerCursor;
    lua = lib.generators.mkLuaInline;
  in {
    monitor = [
      { output = "eDP-1"; mode = "preferred"; position = "auto"; scale = 1.5; }
      { output = "HDMI-A-1"; mode = "highres"; position = "auto-up"; scale = "auto"; }
    ];

    env = map (kv: { _args = kv; }) [
      [ "CLUTTER_BACKEND" "wayland" ]
      [ "GDK_BACKEND" "wayland,x11,*" ]
      [ "SDL_VIDEODRIVER" "wayland" ]
      [ "XDG_CURRENT_DESKTOP" "Hyprland" ]
      [ "XDG_SESSION_DESKTOP" "Hyprland" ]
      [ "XDG_SESSION_TYPE" "wayland" ]
      [ "QT_AUTO_SCREEN_SCALE_FACTOR" "1" ]
      [ "QT_QPA_PLATFORM" "wayland;xcb" ]
      [ "QT_QPA_PLATFORMTHEME" "qt5ct" ]
      [ "QT_STYLE_OVERRIDE" "kvantum" ]
      [ "QT_WAYLAND_DISABLE_WINDOWDECORATION" "1" ]
      [ "ELECTRON_OZONE_PLATFORM_HINT" "auto" ]
      [ "GTK_THEME" config.gtk.theme.name ]
      [ "XCURSOR_THEME" pointer.name ]
      [ "XCURSOR_SIZE" (toString pointer.size) ]
    ];

    on = {
      _args = [
        "hyprland.start"
        (lua ''
          function()
            hl.exec_cmd("hyprctl setcursor ${pointer.name} ${toString pointer.size}")
          end'')
      ];
    };

    config = {
      general = {
        gaps_in = 0;
        gaps_out = 0;

        border_size = 3;
        col = {
          active_border = "rgb(${colors.blue})";
          inactive_border = "rgb(${colors.gray0})";
        };

        resize_on_border = true;

        # Please see https://wiki.hypr.land/Configuring/Tearing/ before you turn this on
        allow_tearing = false;

        layout = "master";
      };

      dwindle = {
        preserve_split = true;
      };

      master = {
        new_status = "slave";
        new_on_active = "after";
      };

      decoration = {
        rounding = 0;

        active_opacity = 1.0;
        inactive_opacity = 1.0;
        fullscreen_opacity = 1.0;

        dim_inactive = false;

        blur.enabled = false;
        shadow.enabled = false;
      };

      animations.enabled = false;

      input = {
        kb_layout = "us";
        kb_variant = "altgr-intl";
        kb_options = "caps:swapescape";
        repeat_delay = 125;
        repeat_rate = 30;

        follow_mouse = 1;
        accel_profile = "flat";
        sensitivity = 0.5; # -1.0 - 1.0, 0 means no modification.

        touchpad = {
          disable_while_typing = false;
          natural_scroll = true;
          tap_to_click = true;
          tap_and_drag = true;
          scroll_factor = 0.5;
        };
      };

      misc = {
        animate_manual_resizes = true;
        animate_mouse_windowdragging = true;
        disable_autoreload = true;
        disable_hyprland_logo = true;
        force_default_wallpaper = 0;
        exit_window_retains_fullscreen = true;
        vrr = 1;
      };

      binds = {
        allow_workspace_cycles = true;
        movefocus_cycles_fullscreen = true;
      };

      xwayland = {
        enabled = true;
        force_zero_scaling = true;
      };
    };

    # Only used if animations.enabled is switched back on.
    curve = {
      _args = [
        "easeOutQuart"
        { type = "bezier"; points = [ [ 0.25 1 ] [ 0.5 1 ] ]; }
      ];
    };

    animation = map
      (a: { enabled = true; bezier = "easeOutQuart"; } // a)
      [
        { leaf = "windows"; speed = 3; style = "slide"; }
        { leaf = "layers"; speed = 3; style = "fade"; }
        { leaf = "fade"; speed = 3; }
        { leaf = "border"; speed = 5; }
        { leaf = "workspaces"; speed = 5; style = "slide"; }
        { leaf = "specialWorkspace"; speed = 5; style = "slidevert"; }
      ];

    gesture = [
      { fingers = 3; direction = "horizontal"; action = "workspace"; }
      {
        fingers = 3;
        direction = "up";
        action = lua ''function() hl.exec_cmd("dms ipc hypr openOverview") end'';
      }
      {
        fingers = 3;
        direction = "down";
        action = lua ''function() hl.exec_cmd("dms ipc hypr closeOverview") end'';
      }
      { fingers = 4; direction = "swipe"; action = "move"; }
      { fingers = 4; direction = "swipe"; mods = "SUPER"; action = "resize"; }
    ];
  };
}
