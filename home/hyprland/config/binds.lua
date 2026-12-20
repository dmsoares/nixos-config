-- Keybinds.  Loaded from hyprland.lua (see binds.nix).
-- Dispatchers: https://wiki.hypr.land/Configuring/Core/Dispatchers/
-- API reference: share/hypr/stubs/hl.meta.lua in the Hyprland package.

local browser = "google-chrome-stable"
local editor = "zeditor"
local fileManager = "thunar"
local terminal = "ghostty"

-- Send a layout message, keeping the focused window's fullscreen state.
-- Master-layout messages (cyclenext, swapnext, focusmaster, ...) ignore
-- binds.movefocus_cycles_fullscreen, which only covers the focus dispatcher,
-- so the state is captured and reapplied by hand.
local function layoutKeepingFullscreen(msg)
    return function()
        local w = hl.get_active_window()
        local internal = w and w.fullscreen or 0
        local client = w and w.fullscreen_client or 0
        hl.dispatch(hl.dsp.layout(msg))
        if internal ~= 0 then
            hl.dispatch(hl.dsp.window.fullscreen_state({
                internal = internal, client = client, action = "set",
            }))
        end
    end
end

local function focusOnThisMonitor(workspace)
    return hl.dsp.focus({ workspace = workspace, on_current_monitor = true })
end

-- Jump to the Music workspace (starting Spotify if needed), or back again.
local function toggleMusic()
    local ws = hl.get_active_workspace()
    if ws and ws.name == "Music" then
        hl.dispatch(focusOnThisMonitor("previous"))
    else
        hl.exec_cmd("pgrep -x .spotify-wrapped || spotify")
        hl.dispatch(focusOnThisMonitor("name:Music"))
    end
end

-- Compositor commands
hl.bind("SUPER + P", hl.dsp.window.pseudo())
hl.bind("SUPER + F", hl.dsp.window.float())
hl.bind("SUPER + Q", hl.dsp.window.close())
-- internal 1 = maximize (keeps gaps + bar), client 0 = app is never told it
-- is fullscreen, so Chromium/Chrome stays out of presentation mode.
-- fullscreen_state defaults to "set", not "toggle" (verified on 0.57.2).
hl.bind("SUPER + Space", hl.dsp.window.fullscreen_state({ internal = 1, client = 0, action = "toggle" }))
-- true edge-to-edge fullscreen, app aware (for video/games)
hl.bind("SUPER + SHIFT + Space", hl.dsp.window.fullscreen({ mode = "fullscreen" }))
hl.bind("SUPER + C", hl.dsp.window.center())
hl.bind("SUPER + SHIFT + P", hl.dsp.window.pin())

-- Move focus
hl.bind("SUPER + up", layoutKeepingFullscreen("cycleprev loop"))
hl.bind("SUPER + K", layoutKeepingFullscreen("cycleprev loop"))
hl.bind("SUPER + down", layoutKeepingFullscreen("cyclenext loop"))
hl.bind("SUPER + J", layoutKeepingFullscreen("cyclenext loop"))
hl.bind("SUPER + M", layoutKeepingFullscreen("focusmaster master"))

-- Move windows
hl.bind("SUPER + SHIFT + up", layoutKeepingFullscreen("swapprev loop"))
hl.bind("SUPER + SHIFT + K", layoutKeepingFullscreen("swapprev loop"))
hl.bind("SUPER + SHIFT + down", layoutKeepingFullscreen("swapnext loop"))
hl.bind("SUPER + SHIFT + J", layoutKeepingFullscreen("swapnext loop"))
hl.bind("SUPER + SHIFT + M", layoutKeepingFullscreen("swapwithmaster master"))

-- Previous workspace
hl.bind("SUPER + O", focusOnThisMonitor("previous"))

-- Special workspace
hl.bind("SUPER + grave", hl.dsp.workspace.toggle_special("magic"))
hl.bind("SUPER + SHIFT + grave", hl.dsp.window.move({ workspace = "special:magic" }))

-- Cycle workspaces
hl.bind("SUPER + bracketleft", focusOnThisMonitor("m-1"))
hl.bind("SUPER + bracketright", focusOnThisMonitor("m+1"))

-- Cycle monitors
hl.bind("SUPER + Y", hl.dsp.focus({ monitor = "+1" }))

-- Send focused workspace to left/right monitors
hl.bind("SUPER + SHIFT + ALT + bracketleft", hl.dsp.workspace.move({ monitor = "l" }))
hl.bind("SUPER + SHIFT + ALT + bracketright", hl.dsp.workspace.move({ monitor = "r" }))

-- Applications
hl.bind("SUPER + Return", hl.dsp.exec_cmd(terminal))
hl.bind("SUPER + B", hl.dsp.exec_cmd(browser))
hl.bind("SUPER + U", hl.dsp.exec_cmd("emacsclient -c -a ''"))
hl.bind("SUPER + SHIFT + U", hl.dsp.exec_cmd(editor))
hl.bind("SUPER + N", hl.dsp.exec_cmd(fileManager))
hl.bind("SUPER + S", toggleMusic)

hl.bind("SUPER + Escape", hl.dsp.exec_cmd("dms ipc lock lock"))
hl.bind("SUPER + SHIFT + Escape", hl.dsp.exec_cmd("dms ipc powermenu open"))

-- Launchers (on key release)
hl.bind("SUPER + slash", hl.dsp.exec_cmd("dms ipc spotlight open"), { release = true })
hl.bind("SUPER + SHIFT + slash",
    hl.dsp.exec_cmd("rofi -modi emoji -show emoji -emoji-mode copy"), { release = true })

-- Screenshots
hl.bind("Print", hl.dsp.exec_cmd("dms screenshot region"))
hl.bind("CTRL + Print", hl.dsp.exec_cmd("dms screenshot full --cursor on"))
hl.bind("ALT + Print", hl.dsp.exec_cmd("dms screenshot all --cursor on"))

-- Workspaces 1-10 on keys 1-9, 0
for i = 1, 10 do
    local key = tostring(i % 10)
    local ws = tostring(i)
    hl.bind("SUPER + " .. key, focusOnThisMonitor(ws))
    hl.bind("SUPER + SHIFT + " .. key, hl.dsp.window.move({ workspace = ws }))
    hl.bind("ALT + SHIFT + " .. key, hl.dsp.window.move({ workspace = ws, follow = false }))
end

-- Resize and move windows (repeat while held)
local step = 20
for _, d in ipairs({
    { keys = { "left", "H" }, x = -step, y = 0 },
    { keys = { "right", "L" }, x = step, y = 0 },
    { keys = { "up", "K" }, x = 0, y = -step },
    { keys = { "down", "J" }, x = 0, y = step },
}) do
    for _, key in ipairs(d.keys) do
        hl.bind("SUPER + CTRL + " .. key,
            hl.dsp.window.resize({ x = d.x, y = d.y, relative = true }), { repeating = true })
        hl.bind("SUPER + ALT + " .. key,
            hl.dsp.window.move({ x = d.x, y = d.y, relative = true }), { repeating = true })
    end
end

-- Media keys (also work on the lock screen)
hl.bind("XF86AudioMute", hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"), { locked = true })
hl.bind("XF86AudioMicMute", hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"), { locked = true })
hl.bind("XF86RFKill", hl.dsp.exec_cmd("networkctl toggle-network"), { locked = true })

hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%+"),
    { locked = true, repeating = true })
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-"),
    { locked = true, repeating = true })
hl.bind("XF86MonBrightnessUp", hl.dsp.exec_cmd("dms ipc brightness increment 5 backlight:amdgpu_bl1"),
    { locked = true, repeating = true })
hl.bind("XF86MonBrightnessDown", hl.dsp.exec_cmd("dms ipc brightness decrement 5 backlight:amdgpu_bl1"),
    { locked = true, repeating = true })

-- Mouse: SUPER + left drag moves, SUPER + right drag (or SUPER + ALT + left) resizes
hl.bind("SUPER + mouse:272", hl.dsp.window.drag(), { mouse = true })
hl.bind("SUPER + mouse:273", hl.dsp.window.resize(), { mouse = true })
hl.bind("SUPER + ALT + mouse:272", hl.dsp.window.resize(), { mouse = true })
