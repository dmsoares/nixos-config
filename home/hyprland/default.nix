args@{ ... }:
let programs = import ./programs args;
in {
  imports = [ ./config programs ];

  wayland.windowManager.hyprland = {
    enable = true;
    # 26.05 changed the default to "lua"; this config is written in hyprlang.
    configType = "hyprlang";
    systemd = {
      enable = true;
      variables = [ "--all" ];
    };
  };
}
