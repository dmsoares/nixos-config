{ config, ... }:
let rootPath = "${config.home.homeDirectory}/nixos-config/home";
in {
  imports = [ ./alacritty ./fzf ./git ./neovim ./tmux ./zsh ];

  xdg.configFile."doom".source =
    config.lib.file.mkOutOfStoreSymlink "${rootPath}/programs/doom";
  xdg.configFile."zed".source =
    config.lib.file.mkOutOfStoreSymlink "${rootPath}/programs/zed";

  programs = {
    bat.enable = true;

    direnv = {
      enable = true;
      nix-direnv.enable = true;
    };

    gpg.enable = true;

    htop = {
      enable = true;
      settings = {
        sort_direction = true;
        sort_key = "PERCENT_CPU";
      };
    };

    btop.enable = true;

    jq.enable = true;

    ssh = {
      enable = true;
      enableDefaultConfig = false;
      settings."*" = {
        ForwardAgent = false;
        AddKeysToAgent = "no";
        Compression = false;
        ServerAliveInterval = 0;
        ServerAliveCountMax = 3;
        HashKnownHosts = false;
        UserKnownHostsFile = "~/.ssh/known_hosts";
        ControlMaster = "no";
        ControlPath = "~/.ssh/master-%r@%n:%p";
        ControlPersist = "no";
      };
    };
  };
}
