{
  # Binds are plain Lua: several of them are functions (fullscreen-preserving
  # layout messages, the Music toggle), which the Lua API runs in-process.
  wayland.windowManager.hyprland.extraLuaFiles.binds.content = ./binds.lua;
}
