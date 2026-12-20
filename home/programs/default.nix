{ config, ... }:
let rootPath = "${config.home.homeDirectory}/nixos-config/home";
in {
  imports = [ ./alacritty ./fzf ./ghostty ./git ./neovim ./tmux ./zsh ];

  xdg.configFile."doom".source =
    config.lib.file.mkOutOfStoreSymlink "${rootPath}/programs/doom";
  xdg.configFile."zed".source =
    config.lib.file.mkOutOfStoreSymlink "${rootPath}/programs/zed";
  xdg.configFile."television".source =
    config.lib.file.mkOutOfStoreSymlink "${rootPath}/programs/television";
  # config.yml only: gh writes it in place (`gh config set`, `gh alias`), which
  # keeps the link.  hosts.yml holds the auth token and must stay out of git.
  xdg.configFile."gh/config.yml".source =
    config.lib.file.mkOutOfStoreSymlink "${rootPath}/programs/gh/config.yml";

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
