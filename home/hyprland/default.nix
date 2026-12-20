args@{ ... }:
let programs = import ./programs args;
in {
  imports = [ ./config programs ];

  wayland.windowManager.hyprland = {
    enable = true;
    # Hyprland 0.57 (nixpkgs 26.11) reads only the Lua config format.
    configType = "lua";
    systemd = {
      enable = true;
      variables = [ "--all" ];
    };
  };
}
