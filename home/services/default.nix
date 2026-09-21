{ ... }: {
  imports = [ ./gpg-agent ];

  services = {
    gnome-keyring = {
      enable = true;
      components = [ "pkcs11" "secrets" "ssh" ];
    };

    tailscale-systray.enable = true;
  };
}
