{ ... }: {
  programs.neovim = {
    enable = true;
    # Adopt the 26.05 defaults; no plugin here uses the Ruby/Python providers.
    withRuby = false;
    withPython3 = false;
    extraConfig = ''
      set clipboard+=unnamedplus
    '';
  };
}
