# dotfiles

These are the dotfiles of my ThinkPad X13 Gen 1 (AMD) running a minimal Fedora 44 with xmonad, Polybar and the Catppuccin Mocha theme with a pink accent. I keep the system as light as possible: every tool is small and single-purpose, and nothing from a full desktop environment is installed unless I need it.

## Layout and installation

Each top-level folder is a [GNU Stow](https://www.gnu.org/software/stow/) package that mirrors the home directory, so `xmonad/.xmonad/xmonad.hs` ends up as `~/.xmonad/xmonad.hs`. I install them with `--no-folding`, which creates real directories and links only the files; thus, programs can still write their own files next to mine.

```sh
git clone https://github.com/zekefarioli-arch/dotfiles.git ~/dotfiles
cd ~/dotfiles
stow --no-folding -t ~ xmonad polybar bin alacritty tmux nvim rofi dunst gtk qt x11 xdg claude micro
```

| Package | What it configures |
|---|---|
| `xmonad` | window manager, action catalog, `keys.conf`, autostart |
| `polybar` | one bar per monitor, fed by xmonad |
| `bin` | scripts in `~/.local/bin` (shortcut tools, lock screen, OSD, phone) |
| `alacritty`, `tmux`, `starship`, `bash` | terminal, dropdown session and prompt |
| `nvim` | LazyVim for Java (Spring Boot, Gradle, SQL, REST client), Erlang, Elixir, TypeScript and front end |
| `micro` | quick terminal editor with normal shortcuts, Catppuccin Mocha |
| `rofi`, `dunst`, `gtk`, `qt`, `copyq` | launcher, notifications and Catppuccin theming |
| `x11`, `xdg` | X session environment, default apps, user folders |
| `claude` | `~/CLAUDE.md`, the instructions Claude Code reads in every session (sessions start with `claude-new`, per folder: `claude-new [folder]`) |
| `system` | files outside `$HOME`; each one explains in its header how to install it |

Alacritty opens file paths shown on screen: Ctrl+click (Ctrl+Shift+click inside tmux, whose mouse is on) or Ctrl+Shift+O, through `zk-open-path`.

`fotos` opens the phone's camera folder in PCManFM, mounted over Wi-Fi by KDE Connect. The phone's id goes in `~/.config/fotos/device`, which is not in the repo because it is public.

Three scripts set up the rest of a fresh Fedora install: `scripts/fedora-post-install.sh` (codecs, VA-API, snapshots, power profiles), `scripts/install-themes.sh` (GTK, Qt, icons and cursor) and `scripts/setup-printers.sh` (the home printers and the Brother scanner; their addresses are read from `~/.config/printers.env`, which is not in the repo because it is public). The `qtile` package is my old setup; I keep it for reference, but it is not maintained.

`docs/` keeps three living documents: `STATE.md` (what the system has now, what is pending and what is broken), `CHANGELOG.md` (what changed, by date) and `DECISIONS.md` (choices between alternatives and why). Claude Code reads the state file in every session through `~/CLAUDE.md`.

## Shortcuts

I wanted to see every shortcut in one place, run them from that list and change them without editing Haskell. For this reason, xmonad's bindings are split into three parts.

First, `xmonad.hs` defines a catalog of **actions**. Each action has a category, a stable name such as `close-window`, a description, its default shortcuts and the code it runs. The catalog also includes actions with no shortcut, such as "move the window to workspace 3 and follow it". At startup, xmonad exports the catalog to `~/.cache/xmonad/actions.tsv`.

Second, `~/.xmonad/keys.conf` says which shortcuts each action has, one line per action:

```
close-window              M-w  M-S-c
swap-master
```

An action missing from the file keeps its defaults, and an action listed alone has none. xmonad reads the file at startup, so a change only needs `xmonad --restart`, which takes about a second and keeps the windows open. If the file contains an unknown action, an invalid shortcut or a shortcut used twice, xmonad still starts and reports the problem in a notification.

Third, two rofi tools work on top of these files:

| Keys | Tool | What it does |
|---|---|---|
| `Super + F1` or `Super + /` | `keybinds` | Lists every shortcut by category, including tmux, Neovim and other apps (`app-keys.tsv`). Enter runs the selected shortcut on the window I was using. |
| `Super + Shift + F1` or `Super + Shift + /` | `keys-editor` | Changes, adds (up to two per action), removes or resets shortcuts. I press the new combination instead of typing it. |

The editor captures the combination by grabbing the keyboard through libX11, so it works even for combinations that xmonad already uses. If the new shortcut belongs to another action, it asks before moving it; if it has no modifier, it warns me, because typing that key anywhere would run the action. The editor also has a small command line (`keys-editor list`, `set`, `remove`, `reset`, `free`).

When the cheat sheet runs an xmonad shortcut, it replays it by keycode. I learnt this the hard way: simulating `Ctrl + F5` with `xdotool key` added Alt, sent `Ctrl + Alt + F5` and switched me to a text console.

Besides the window manager actions, the catalog has screenshots of an area, the active window, the monitor under the mouse or every monitor. Each screenshot is copied to the clipboard and saved in `~/Pictures/Screenshots`, and there are a few utilities as well, such as suspend, the browser, the phone screen and the microphone. For anything else, the editor's **+ New action** asks for a description and a shell command and saves it in `~/.xmonad/actions.conf`. For instance, an action that runs `flatpak run com.spotify.Client` then gets a shortcut like any built-in one, and it can be renamed, changed or deleted from the editor.

To add a built-in action, I add an `Action` line to the catalog in `xmonad.hs` and recompile with `Super + Q`; after that, the editor and the cheat sheet show it automatically. `Super + Q` runs `xmonad-reload`: it compiles first and restarts xmonad only if that worked, with the message "xmonad configuration reloaded". If `xmonad.hs` has an error xmonad is not restarted (it keeps running as it was), the error is shown in a floating terminal window (place, explanation, the lines of the file around it and a hint; select and copy from it, `c` copies it all) and is already on the clipboard.

The shared Python code lives in `bin/.local/lib/xmonad-keys/xkeys.py`, and the tests cover the conversions, the editor's changes to `keys.conf` and the cheat sheet rows. They only use the standard library and temporary files:

```sh
python3 -m unittest discover -s tests -v
```

The main limitation is that a shortcut for another app, such as tmux or Neovim, only works from the cheat sheet if that app was the active window when I opened it.

## Polybar

xmonad starts the bars itself. At startup and whenever a monitor is connected or disconnected, it runs `launch-bars.sh`, which kills every bar and starts one per monitor. Starting from scratch each time means that no bar is left behind for a monitor that is gone. The bar on the first monitor carries the system tray.

Each bar reads its own screen's text, which xmonad publishes in the `_XMONAD_LOG_N` root property. It shows the focused-monitor block (hidden with a single monitor), the workspaces, the layout, the focused window and an orange badge while the dropdown terminal covers the screen. `Super + B`, `Super + Ctrl + B` and `Super + Shift + B` hide the main bar, the secondary bar and all bars.

`Super + S` (also `Super + Shift + .`) moves the focus to the next monitor and `Super + Shift + ,` to the previous one, wrapping around. The new monitor gets a pink frame for a fraction of a second (`monitor-flash`) and the pointer goes into its focused window. `Super + Z` finds the mouse: a pink target (ring and cross lines) closes in on the pointer. `Super + Ctrl + 1…9` shows workspace N on the focused monitor, like `Super + 1…9`.

Moving the mouse pointer with the keyboard's own mouse keys (the NEO ERGO's mouse device) shows a pink crosshair across all monitors, with a small empty square at the pointer, that follows it and fades out when it stops. `kbd-mouse-watch` does it (started by `autostart.sh` when `xinput` is installed; it needs the keyboard's device name, see the script) and the drawing is `monitor-flash --follow`. The trackball does not trigger it.

I have only tested the hot-plugging with simulated monitors so far, so my next step is to confirm it with a real external monitor.

## Calendar

Clicking the date on the bar toggles a small calendar in the bottom-right corner (`mini-calendar`, GTK 3 with Catppuccin CSS). The week starts on Sunday, the arrows change month and only today is highlighted. Days with events are bold and carry a pink dot, and the events of the selected day are listed below the month.

The events come from Google Calendar's secret iCal addresses, which I keep outside the repository in `~/.config/mini-calendar/ics-url` (mode 600), because anyone with one of those addresses can read the calendar. `calevents.py` downloads them at most every 15 minutes and expands recurring events with `python3-icalendar` and `dateutil`.

To add or change events, I type in the **Ask Claude…** box, for example "Dentist Friday 3pm". The calendar starts a headless Claude Code session as soon as the box gets the focus, because claude.ai connectors connect a few seconds after the session starts, and then sends the request. The session can only use the Google Calendar connector tools. Claude's one-line answer appears in the window and as a notification, and the feeds are refreshed so the new event shows up at once.

For the full calendar I use a separate Brave profile that works as its own app (`google-calendar`, launcher `Google Calendar` in rofi):

| Keys | What it does |
|---|---|
| `Super + Shift + C` | Opens Google Calendar in that profile, as a tiled window (also the mini calendar's button) |
| `Super + Ctrl + C` | Opens that profile's extensions, with Claude and the Catppuccin Mocha theme in the Chrome Web Store |
| `Ctrl + E` | Inside the calendar, opens or closes the Claude extension in a side panel |

The profile has its own window class, extensions, theme and Google login, and xmonad pushes Brave's tabs and address bar off the top of the screen (the same `WebPanel-*` rule as `webapp --panel`), so it looks like an app and stays in the layout; it used to be fullscreen, which covered the bar and did not fit xmonad's layouts. I first tried a real app window (`brave --app`, which is also what tools such as Web App Hub create), but app windows have no side panel, and the Claude extension needs normal windows for its tab groups, so it cannot run there. The script's header lists the first-run steps.

## Wallpaper
`zk-wallpaper` gives each monitor its own image from `~/Pictures/catpuccin` (`ZK_WALLPAPER_DIR` changes the folder). `Super + u` opens rofi: choose the monitor, then the image (with thumbnails) or "Random". From a terminal: `zk-wallpaper set N IMAGE`, `random [N]`, `list` and `apply` (what `autostart.sh` runs at login). The choice is saved in `~/.config/zk-wallpaper/images`, one image per line in the order of `xrandr --listmonitors`. Painted with `feh`.

## Updates
`zk-upgrade` updates everything in one go: `sudo apt update && upgrade`, then the programs installed by hand: `agy` (its own `agy update`), Neovim (official tarball in `~/.local/nvim-linux-x86_64`, checked against the release's sha256; the old copy stays in `nvim-linux-x86_64.old` for one generation). `--check` only compares versions, `--no-apt` skips apt, `-y` skips the question before a Neovim minor jump (0.12 to 0.13 can break plugins). A step that fails does not stop the others. WezTerm (its nightly `.deb`; the installed and the previous `.deb` are kept in `~/.local/state/zk-upgrade/` to go back to) and Sunshine (the LizardByte `.deb`; it prints the command to restart the service and does not restart it, so a stream is not cut) are installed with `sudo apt install ./file` after checking the sha256 of the release. Chromium keeps its own timer (`chromium-update`); ONLYOFFICE is not covered yet.

## Claude launcher
`machine` shows and changes the name and the fixed address of the computer (the disk may move to another one):
`machine status`, `machine name NAME [--hostname]` and `machine ip N`. The address is a DHCP reservation in the router: the tool
checks the number (1-254, not taken, not in the DHCP pool, not answering) and prints the command to run; it does not
write to the router. The taken numbers are in `home-infra/config/machine-network.conf` (private repo, linked as `~/.config/machine/network.conf`).


`Super + a` opens `claude-pick`, a rofi launcher for Claude Code: it lists the folders where Claude has worked, shows how full the context of each session is, marks folders with unpushed or uncommitted work, and brings a project up to date from GitHub before a session starts. It lives in its own repository, [claude-tools](https://github.com/zekefarioli-arch/claude-tools), cloned in `~/Zeke_projects/claude-tools` and installed with its `install.sh`, because it has nothing specific to this laptop and has to work on the Arch desktop as well.

What stays here is the key (the `claude-pick` action in `xmonad/.xmonad/actions.conf` and `keys.conf`) and `claude/.config/claude-tools/repos`, the list of extra repositories that `claude-fresh` updates when Claude is opened in `~` (the `dotfiles` and `claude-tools` repositories are always included).

## Web apps

`webapp` turns a website into an app with a launcher in rofi, with or without the Claude side panel. It also lives in its own repository, [webapps](https://github.com/zekefarioli-arch/webapps), cloned in `~/Zeke_projects/webapps` and installed with its `install.sh`. Its README explains the two kinds of app, how to make one with the Claude panel, and the choices behind it.

What stays here is the list of my apps, `webapps/.config/webapps/apps.conf` (a stow package, so the same apps appear on both computers after `webapp sync`), the xmonad rule that hides Brave's toolbar in panel apps (`WebAppCrop` in `xmonad.hs`; the standalone version is in the repository's `docs/`), and `google-calendar`, my own script for the calendar app, which uses `webapp fresh`.
