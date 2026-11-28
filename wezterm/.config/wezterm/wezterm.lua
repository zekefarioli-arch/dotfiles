-- ~/.config/wezterm/wezterm.lua — Catppuccin Mocha
local wezterm = require 'wezterm'
local config = wezterm.config_builder()

-- Theme and font (matching xmonad/polybar)
config.color_scheme = 'Catppuccin Mocha'
config.font = wezterm.font('JetBrainsMono Nerd Font', { weight = 'Regular' })
config.font_size = 11.0

-- Window: no decorations (xmonad draws the borders)
config.window_decorations = 'NONE'
config.window_padding = { left = 8, right = 8, top = 6, bottom = 6 }
config.window_background_opacity = 0.95  -- picom does the transparency
config.adjust_window_size_when_changing_font_size = false

-- Tabs: simple bar at the bottom, hidden with a single tab
config.use_fancy_tab_bar = false
config.tab_bar_at_bottom = true
config.hide_tab_bar_if_only_one_tab = true
-- The scheme's own cursor and selection are rosewater; override them with the pink accent
-- (#f5c2e7) so the terminal looks like alacritty.toml. Keys set here win over the scheme.
config.colors = {
  cursor_bg = '#f5c2e7',
  cursor_fg = '#1e1e2e',
  cursor_border = '#f5c2e7',
  selection_bg = '#f5c2e7',
  selection_fg = '#1e1e2e',
  tab_bar = {
    background = '#1e1e2e',
    active_tab = { bg_color = '#f5c2e7', fg_color = '#1e1e2e' },
    inactive_tab = { bg_color = '#313244', fg_color = '#cdd6f4' },
    inactive_tab_hover = { bg_color = '#45475a', fg_color = '#cdd6f4' },
    new_tab = { bg_color = '#1e1e2e', fg_color = '#6c7086' },
    new_tab_hover = { bg_color = '#313244', fg_color = '#cdd6f4' },
  },
}

-- Cursor and behavior
config.default_cursor_style = 'SteadyBar'
config.scrollback_lines = 10000
config.audible_bell = 'Disabled'
config.check_for_updates = false  -- nightly .deb installed by hand (no apt repo on this desktop)

-- Send Shift/Ctrl+Enter as CSI u so they reach apps such as Claude Code as distinct keys,
-- also through tmux (same as the Alacritty bindings).
config.keys = {
  { key = 'Enter', mods = 'SHIFT', action = wezterm.action.SendString '\x1b[13;2u' },
  { key = 'Enter', mods = 'CTRL', action = wezterm.action.SendString '\x1b[13;5u' },
}

-- Per-machine overrides (font size...) go in local.lua, which is not in the repo: a table
-- like `return { font_size = 10.5 }`. A missing file is skipped, as with Alacritty's local.toml.
local ok, machine = pcall(dofile, wezterm.config_dir .. '/local.lua')
if ok and type(machine) == 'table' then
  for key, value in pairs(machine) do
    config[key] = value
  end
end

return config
