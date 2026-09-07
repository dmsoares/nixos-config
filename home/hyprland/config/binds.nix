{ ... }: {
  wayland.windowManager.hyprland.settings = {
    bind = let
      browser = "google-chrome-stable";
      editor = "zeditor";
      fileManager = "thunar";
      # layoutmsg commands (cyclenext/cycleprev/focusmaster/swapnext/swapprev/
      # swapwithmaster) ignore binds:movefocus_cycles_fullscreen (that only
      # covers the movefocus dispatcher), so fullscreen state has to be
      # captured and reapplied by hand around the layoutmsg call.
      layoutMsg = msg:
        "bash -c '" + "F=$(hyprctl activewindow -j); "
        + "FS=$(echo \"$F\" | jq -r .fullscreen); "
        + "FC=$(echo \"$F\" | jq -r .fullscreenClient); "
        + "hyprctl dispatch layoutmsg \"${msg}\"; "
        + "if [ \"$FS\" != \"0\" ]; then hyprctl dispatch fullscreenstate \"$FS $FC\"; fi"
        + "'";
      cycleFocus = direction: layoutMsg "${direction} loop";
    in [
      # Compositor commands
      "SUPER, P, pseudo"
      # "SUPER, S, togglesplit"
      "SUPER, F, togglefloating"
      "SUPER, Q, killactive"
      # internal 1 = maximize (keeps gaps + bar), client 0 = app is never told
      # it is fullscreen, so Chromium/Chrome stays out of presentation mode
      "SUPER, Space, fullscreenstate, 1 0"
      # true edge-to-edge fullscreen, app aware (for video/games)
      "SUPER_SHIFT, Space, fullscreen, 0"
      "SUPER, C, centerwindow"
      "SUPER_SHIFT, P, pin"

      # Move focus
      "SUPER, up, exec, ${cycleFocus "cycleprev"}"
      "SUPER, K, exec, ${cycleFocus "cycleprev"}"
      "SUPER, down, exec, ${cycleFocus "cyclenext"}"
      "SUPER, J, exec, ${cycleFocus "cyclenext"}"

      "SUPER, M, exec, ${layoutMsg "focusmaster master"}"

      # Move windows
      "SUPER_SHIFT, up, exec, ${layoutMsg "swapprev loop"}"
      "SUPER_SHIFT, K, exec, ${layoutMsg "swapprev loop"}"
      "SUPER_SHIFT, down, exec, ${layoutMsg "swapnext loop"}"
      "SUPER_SHIFT, J, exec, ${layoutMsg "swapnext loop"}"

      "SUPER_SHIFT, M, exec, ${layoutMsg "swapwithmaster master"}"

      # Cycle through windows
      "SUPER, o, focusworkspaceoncurrentmonitor, previous"

      # Special workspaces
      "SUPER, grave, togglespecialworkspace, magic"
      "SUPER_SHIFT, grave, movetoworkspace, special:magic"

      # Cycle workspaces
      "SUPER, bracketleft, focusworkspaceoncurrentmonitor, m-1"
      "SUPER, bracketright,focusworkspaceoncurrentmonitor, m+1"

      # Cycle monitors
      "SUPER, Y, focusmonitor, +1"

      # Send focused workspace to left/right monitors
      "SUPER_SHIFT ALT, bracketleft, movecurrentworkspacetomonitor, l"
      "SUPER_SHIFT ALT, bracketright, movecurrentworkspacetomonitor, r"

      # Application Shortcuts
      "SUPER, Return, exec, alacritty"
      "SUPER, B, exec, ${browser}"
      "SUPER, U, exec, emacsclient -c -a ''"
      "SUPER_SHIFT, U, exec, ${editor}"
      "SUPER, N, exec, ${fileManager}"
      "SUPER, S, exec, bash -c 'if hyprctl activeworkspace | grep -q Music; then hyprctl dispatch focusworkspaceoncurrentmonitor previous; else (pgrep -x .spotify-wrapped || (spotify &)); hyprctl dispatch focusworkspaceoncurrentmonitor name:Music; fi'"

      "SUPER, ESCAPE, exec, dms ipc lock lock"
      "SUPER_SHIFT, ESCAPE, exec, dms ipc powermenu open"

      # Screenshot
      ", Print, exec, dms screenshot region"
      "CTRL, Print, exec, dms screenshot full --cursor on"
      "ALT, Print, exec, dms screenshot all --cursor on"
    ] ++ builtins.concatLists (builtins.genList (x:
      let ws = let c = (x + 1) / 10; in builtins.toString (x + 1 - (c * 10));
      in [
        "SUPER, ${ws}, focusworkspaceoncurrentmonitor, ${toString (x + 1)}"
        "SUPER_SHIFT, ${ws}, movetoworkspace, ${toString (x + 1)}"
        "ALT_SHIFT, ${ws}, movetoworkspacesilent, ${toString (x + 1)}"
      ]) 10);

    binde = [
      # Resize windows
      "SUPER_CTRL, left, resizeactive, -20 0"
      "SUPER_CTRL, H, resizeactive, -20 0"
      "SUPER_CTRL, right, resizeactive,  20 0"
      "SUPER_CTRL, L, resizeactive,  20 0"
      "SUPER_CTRL, up, resizeactive,  0 -20"
      "SUPER_CTRL, K, resizeactive,  0 -20"
      "SUPER_CTRL, down, resizeactive,  0 20"
      "SUPER_CTRL, J, resizeactive,  0 20"

      # Move windows
      "SUPER_ALT, left, moveactive, -20 0"
      "SUPER_ALT, H, moveactive, -20 0"
      "SUPER_ALT, right, moveactive,  20 0"
      "SUPER_ALT, L, moveactive,  20 0"
      "SUPER_ALT, up, moveactive,  0 -20"
      "SUPER_ALT, K, moveactive,  0 -20"
      "SUPER_ALT, down, moveactive,  0 20"
      "SUPER_ALT, J, moveactive,  0 20"
    ];

    bindr = [
      # Launcher
      "SUPER, slash, exec, dms ipc spotlight open"
      "SUPER_SHIFT, slash, exec, rofi -modi emoji -show emoji -emoji-mode copy"
    ];

    bindl = [
      # Toggle mute
      ",XF86AudioMute, exec, wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"
      ",XF86AudioMicMute, exec, wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle # Kept original"

      # Toggle airplane mode
      ",XF86RFKill, exec, networkctl toggle-network"
    ];

    bindle = [
      # Audio control
      ",XF86AudioRaiseVolume, exec, wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%+"
      ",XF86AudioLowerVolume, exec, wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-"

      # Brightness control
      ",XF86MonBrightnessUp, exec, dms ipc brightness increment 5 backlight:amdgpu_bl1"
      ",XF86MonBrightnessDown, exec, dms ipc brightness decrement 5 backlight:amdgpu_bl1"
    ];

    # Mouse bindings
    bindm = [
      "SUPER, mouse:272, movewindow"
      "SUPER, mouse:273, resizewindow"
      "SUPER ALT, mouse:272, resizewindow"
    ];
  };
}
