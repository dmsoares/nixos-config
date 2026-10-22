{ inputs, pkgs, ... }: {
  imports = [
    inputs.dms.homeModules.dank-material-shell
    inputs.danksearch.homeModules.default
    inputs.dms-plugin-registry.homeModules.default
  ];

  programs.dank-material-shell = {
    enable = true;

    plugins = {
      batteryPlus.enable = true;
      nixMonitor.enable = true;
      emojiLauncher.enable = true;
      calculator.enable = true;
    };
  };

  programs.dsearch.enable = true;

  home = {
    packages = with pkgs; [
      dgop
    ];
  };
}
