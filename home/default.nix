args@{
  config,
  pkgs,
  pkgs-unstable,
  ...
}:

let
  username = "decio";
  homeDirectory = "/home/${username}";
  configHome = "${homeDirectory}/.config";

  theme = {
    package = pkgs.colloid-gtk-theme;
    name = "Colloid-Dark";
  };

  iconTheme = {
    name = "Papirus-Dark";
    package = pkgs.papirus-icon-theme;
  };

  cursor = {
    name = "capitaine-cursors";
    package = pkgs.capitaine-cursors;
    size = 24;
  };

  hyprland = import ./hyprland args;

in
{
  imports = [
    hyprland
    ./services
    ./programs
  ];

  # Theme selection — change to "gruvbox-dark" to switch all themed components
  # theme.name = "gruvbox-dark";

  home = {
    inherit username homeDirectory;

    packages = with pkgs; [
      # apps
      anki
      claude-code
      pkgs-unstable.ccusage
      discord
      gimp
      godot
      google-chrome
      gscreenshot
      kazam
      insomnia
      (pkgs.callPackage ./pkgs/orca.nix { })
      atril
      pkgs-unstable.telegram-desktop
      spotify
      emacs
      pkgs-unstable.obsidian
      vlc
      watchman
      pkgs-unstable.zed-editor
      file-roller
      vscode
      zoom-us
      syncthing
      syncthingtray

      # beam
      beam27Packages.erlang
      beamPackages.elixir
      pkgs-unstable.gleam
      rebar3

      # c/c++
      gcc

      # haskell
      pkgs-unstable.cabal2nix
      pkgs-unstable.nix-prefetch-git
      pkgs-unstable.cabal-install
      pkgs-unstable.ghc
      pkgs-unstable.haskellPackages.haskell-language-server
      pkgs-unstable.haskellPackages.fourmolu
      pkgs-unstable.haskellPackages.cabal-gild

      # js
      nodejs
      pnpm

      # lean4
      pkgs-unstable.elan

      # markdown
      mdl
      texliveMedium # Emacs org mode

      # misc
      alsa-lib
      fd
      fzf
      gh
      jq
      gnome-themes-extra
      gnumake
      graphviz
      haskellPackages.hoogle
      inotify-tools
      libnotify
      libqalculate
      fastfetch
      openssl
      pandoc
      pavucontrol
      peek
      ripgrep
      shellcheck
      television
      xwininfo
      xclip
      zlib

      # nix
      nil
      nixd
      nixfmt

      # python
      python3
    ];

    sessionVariables = {
      BROWSER = "google-chrome-stable";
      EDITOR = "nvim";
      TERMINAL = "ghostty";
    };

    pointerCursor = {
      enable = true;
      gtk.enable = true;
      x11.enable = true;
      name = cursor.name;
      package = cursor.package;
      size = cursor.size;
    };

    stateVersion = "23.11";
  };

  xdg = {
    enable = true;
    inherit configHome;
    portal = {
      enable = true;
      extraPortals = [ pkgs.xdg-desktop-portal-gtk ];
      config = {
        common = {
          default = [ "gtk" ];
        };
      };
    };
  };

  programs = {
    home-manager.enable = true;
  };

  gtk = {
    enable = true;

    iconTheme = {
      name = iconTheme.name;
      package = iconTheme.package;
    };
    cursorTheme = {
      name = cursor.name;
      package = cursor.package;
    };
    theme = {
      name = theme.name;
      package = theme.package;
    };

    font = {
      package = pkgs.geist-font;
      name = "Geist";
      size = 12;
    };

    gtk2 = {
      extraConfig = "gtk-application-prefer-dark-theme = true";
      configLocation = "${config.xdg.configHome}/gtk-2.0/gtkrc";
    };

    gtk3 = {
      bookmarks = [
        "file://${config.home.homeDirectory}/Dev"
        "file://${config.home.homeDirectory}/Documents"
        "file://${config.home.homeDirectory}/Downloads"
        "file://${config.home.homeDirectory}/Music"
        "file://${config.home.homeDirectory}/Pictures"
        "file://${config.home.homeDirectory}/Videos"
        "file://${config.home.homeDirectory}/Sync"
      ];
      extraConfig.gtk-application-prefer-dark-theme = true;
    };

    # 26.05 changed the default to null; pin the legacy value so GTK4 apps
    # keep using the same theme as GTK3.
    gtk4.theme = config.gtk.theme;
    gtk4.extraConfig.gtk-application-prefer-dark-theme = true;
  };

  dconf.settings = {
    "org/gnome/desktop/interface" = {
      color-scheme = "prefer-dark";
      gtk-theme = theme.name;
    };
  };
}
