{ config, ... }:
let
  inherit (config.theme.colorscheme) xcolors;

  # ANSI colours 0-15, mapped from the theme the same way as alacritty's.
  ansi = with xcolors; [
    gray1 red green peach blue mauve teal white # normal
    gray2 maroon green yellow sapphire pink sky subtext1 # bright
  ];
in
{
  programs.ghostty = {
    enable = true;
    settings = {
      font-family = "FiraCode Nerd Font";
      font-size = 12;
      window-padding-x = 5;
      window-padding-y = 5;

      background = xcolors.black2;
      foreground = xcolors.white;
      palette = builtins.genList (i: "${toString i}=${builtins.elemAt ansi i}") 16;

      # Mouse wheel only; touchpads keep Ghostty's precision default.
      mouse-scroll-multiplier = "discrete:5";
      # Selections also go to the system clipboard, not just primary.
      copy-on-select = "clipboard";
    };
  };
}
