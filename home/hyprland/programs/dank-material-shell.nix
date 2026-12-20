{ config, inputs, pkgs, ... }:
let
  # Link a file kept next to this module in the repo working copy, so it stays
  # writable and app edits show up as git diffs.
  repoFile = name:
    config.lib.file.mkOutOfStoreSymlink
      "${config.home.homeDirectory}/nixos-config/home/hyprland/programs/dank-material-shell/${name}";
in
{
  imports = [
    inputs.dms.homeModules.dank-material-shell
    inputs.danksearch.homeModules.default
    inputs.dms-plugin-registry.homeModules.default
  ];

  programs.dank-material-shell = {
    enable = true;
    # Start DMS as a user service with the graphical session.  Upstream made
    # this opt-in, and nothing in the Hyprland config starts it otherwise.
    systemd.enable = true;

    plugins = {
      batteryPlus.enable = true;
      nixMonitor.enable = true;
      emojiLauncher.enable = true;
      calculator.enable = true;
    };
  };

  # DMS settings live in this repo but stay editable from the DMS GUI.
  #
  # The module's own `settings` option would generate the file into the Nix
  # store, read-only, so every GUI change would fail.  Instead link to the
  # working-copy files: DMS saves via QSaveFile, which resolves symlinks and
  # writes next to the real file, so GUI edits land here as git diffs.
  # Assumes the repo is checked out at ~/nixos-config.
  #
  # Not linked on purpose: the colour files DMS regenerates from the wallpaper
  # (hypr/dms/colors.conf, kitty/dank-*.conf, gtk-*/dank-colors.css,
  # alacritty/dank-theme.toml, dgop/colors.json, firefox.css) -- derived
  # output, not settings -- and hypr/dms/*.conf, which hyprland.conf does not
  # source (Hyprland is configured from ../config).
  xdg.configFile = {
    "DankMaterialShell/settings.json".source = repoFile "settings.json";
    "DankMaterialShell/plugin_settings.json".source =
      repoFile "plugin_settings.json";
    # dsearch and dgop only read these; linked the same way for one pattern.
    "danksearch/config.toml".source = repoFile "danksearch.toml";
    "dgop/keybinds.json".source = repoFile "dgop-keybinds.json";
  };

  programs.dsearch.enable = true;

  home = {
    packages = with pkgs; [
      dux-gop # provides dgop
    ];
  };
}
