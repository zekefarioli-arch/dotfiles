# System state: the details

The full, unabridged version of docs/STATE.md as it was on 2026-12-06, kept so STATE.md can stay short (it is loaded into every session; this file is not). Read the item you need here when the work touches it; when you change something, update the item here and, if the headline changes, the one line in STATE.md.

The current state of this machine (the Ryzen 9 desktop): what is installed and configured, what is
pending and what is known to be broken. Claude Code reads this at the start of
every session; keep it short and true, and update it in the same commit as
the change it describes. History goes in CHANGELOG.md, reasons in
DECISIONS.md.

_Last updated: 2026-12-06_

## Machine
- Ryzen 9 desktop (the 1 TB NVMe, Crucial P310, moved here from the ThinkPad X13 on 2026-10-17; it was the laptop's disk since
  2026-10-13). Hostname `zeke-ryzen9-desktop`. The ThinkPad no longer has this system. 32 GB of RAM since the upgrade (2 x 16 GB Patriot DDR5, "6000 Series", dual channel; EXPO/XMP on, running at 6000 MT/s, checked
  2026-10-21 with `sudo dmidecode -t memory`; 2 of the 4 slots are free). KVM works (AMD-V, `kvm_amd` loaded). Other hardware details: not written down yet.
- Ubuntu 26.04 LTS (server install, minimized, plus the desktop of these dotfiles), kernel 7.0.x, ext4 on LVM (the root volume is 300 GB of the 931 GB disk, extended from the installer's 100 GB on 2026-10-18; about 628 GB stay unassigned in the volume group `ubuntu-vg` for later: `sudo lvextend -r -L +NG /dev/ubuntu-vg/ubuntu-lv`)
  (replaced Fedora 44 on 2026-10-17; plan and package map in docs/UBUNTU-MIGRATION.md; the old Fedora
  disk is kept in a USB enclosure). Hostname `zeke-ryzen9-desktop` (was `zeke-thinkpad`); ufw on (ssh from the LAN only). No snap: snapd is purged and pinned to -10 in `/etc/apt/preferences.d/no-snap` (2026-11-06).
- Wired (`eno1`, MAC 30:c5:99:d2:3b:ee), managed by NetworkManager through netplan; timezone Europe/London, set
  automatically by a NetworkManager dispatcher script. Fixed address `.23` (a DHCP reservation by this MAC in the router, outside
  the pool; made and checked on 2026-10-17). Its MAC is in the NestNetController group `workstations` (protected) on `hs-gateway` since 2026-10-20, so the night cut of the house internet never takes it (tested with only `essential` on and open mode off). The Wi-Fi card (`wlp8s0`) is down;
  the netplan file for `CASITA_5G` is left over from the laptop (it matches `wlp3s0`) and does nothing here.
- User `zeke`; LightDM starts the xmonad session.
- Virtualization (2026-10-17): KVM and libvirt (`qemu:///system`, packages without recommends; user `zeke` is in `libvirt` and `kvm`).
  One VM, `ci-runner`: Ubuntu Server 26.04.1, 6 vCPU, 6 GB, 80 GB, UEFI, CPU shares 256, autostart. It hosts a persistent GitHub Actions
  runners for the private repos `mock-oclock` and `due-card` (one runner each, label `ryzen-vm`; the repository variable `CI_RUNS_ON` of each
  switches its CI between the VM and GitHub's runners; a lock makes the two repos share the VM one job at a time). Two password-protected web panels for it (the runner's current step, the VM's load) are served by nginx on this
  desktop and reachable from the home network only (ufw). The VM may use 6 GB of the 30 GiB of RAM and gives back what it frees (free page reporting on its memory balloon, 2026-10-17): idle it holds about 1.6 GiB of the host, not 5.7; with the 32 GB now installed it is comfortable. Runbook and addresses: home-infra
  `runbooks/ci-runner.md` (private repo). The suspend setting must stay off while it serves CI.
  Memory back to the host (2026-10-18): inside the VM a timer (`ci-trim-memory.timer`, every minute; files in `system/ci-vm/`, installed in the VM as `/usr/local/sbin/ci-trim-memory.sh` and `/etc/systemd/system/ci-trim-memory.{service,timer}`) drops the disk cache and compacts the memory so the free page reporting can return it; it only acts when no `Runner.Worker` runs, the 1-minute load is under 0.30 (about 2 minutes after the last job) and there are 300 MiB of cache or more; it is silent unless it trims. See what it did with `ssh ci@<vm> sudo journalctl -t ci-trim-memory` (works because the VM user `ci` has `NOPASSWD:ALL`, the cloud-init default; `ci-status` also needs `sudo -n` for the trim script); `ci-status` (Super+C) shows what the VM holds on this desktop.
- Sunshine (2026-10-31): game stream host for Moonlight, the LizardByte `.deb` for Ubuntu 26.04 (not Flatpak; no apt repo, so updates are a new download from github.com/LizardByte/Sunshine/releases). Not started at login since 2026-12-19: start it by hand with `systemctl --user start app-dev.lizardbyte.app.Sunshine.service` (xmonad never reaches graphical-session.target, so the unit is not enabled). Web panel `https://localhost:47990`; first visit asks for a user and password. Its ports are open in ufw from the LAN only, 192.168.0.0/24 (47984, 47989, 47990, 48010/tcp; 47998-48000, 48002, 48010/udp; done 2026-10-31).
- ProtonVPN (2026-11-03): no Proton app. `wireguard-tools` plus NetworkManager's own WireGuard support. Own tool `protonvpn-conf` (repo ~/Zeke_projects/protonvpn-conf, public at github.com/zekefarioli-arch/protonvpn-conf; linked in ~/.local/bin): `login` (sign in once by hand in its own Brave profile, ~/.local/share/protonvpn-conf/profile), `refresh`/`list [country]` (server loads, read from the account page's own request), `get <server> --create` (makes this machine's config `<hostname>-<server>` in the account, 13 configs now; without --create it never changes the account), `up <server>`/`down` (autoconnect off). Configs in ~/.config/protonvpn-conf/confs (mode 600, never in a repo). Tried with AR#73. `menu` (Super+y after `xmonad --restart`): rofi, country -> servers by load -> connect, asks before creating a config. Not built: an alert when the connected server reaches 90% load.
- Containers (2026-10-18): rootless Podman 5.7 and `podman-compose` (no daemon; no recommends), for the projects of ~/Zeke_projects/ia_general_workflow_improvement (the code index `appia` image builds and runs). Cargo/rustc 1.99 come from rustup in ~/.cargo (not on PATH by default: `export PATH=$HOME/.cargo/bin:$PATH`).
- Android SDK (2026-11-12), no Android Studio: command-line tools in ~/Android/Sdk (6.7 GB): platform-tools, emulator, platform and build-tools 37, AOSP system image `android-37.0;default;x86_64` (no Play Services) and the Play Store image `android-37.0;google_apis_playstore;x86_64` (Google Maps included; the Google sign-in is done by hand in the emulator window). Two virtual devices (Pixel 8, Android 17, PC keyboard on: `hw.keyboard=yes`): `horarium-api37` (no Google, like the F-Droid build) and `horarium-play` (with Google); both boot in seconds with KVM. Open one: `~/Android/Sdk/emulator/emulator -avd horarium-play`. Tools need `JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64` and `ANDROID_HOME=$HOME/Android/Sdk` (not set globally yet). The new `sdkmanager` also put the Android CLI in ~/.android/bin and ~/.android/cli (about 250 MB); its analytics are off (`hasOptedIn: false` in ~/.android/analytics.settings). Remove everything with `rm -rf ~/Android ~/.android/avd ~/.android/cli ~/.android/bin`.
- MCP (2026-10-18): the code index `appia` (formerly `ia01`; repo code-index-mcp, folder 01_appia) is registered as `appia` in Claude Code (user scope) and in `agy`; `~/.local/bin/appia-mcp` starts its Podman container for the folder you are in (read-only, no network, your own uid through `--userns=keep-id`; `bin/check-container` in the repo verifies it; one data volume per project, `appia-<folder>-<hash>`; the old `ia01-*` volumes and the `ia01:dev` image are unused and can be removed). Parses Python, Rust, JS/TS(X), Java, Elixir, Go, Bash and Erlang. Since 2026-10-20, in `~`, `/` and any folder that is not a git repository it starts no container and answers MCP with no tools and an `instructions` text ("appia is not active here, and why"), so Claude knows at once instead of seeing a failed server.

## Desktop
- Monitor focus (2026-11-28): Super+s / Super+Shift+, and . cycle the focused monitor; after each change `monitor-flash` frames it in pink for ~0.3 s and the pointer moves into the focused window (xmonad's `landOnMonitor`). Super+z (`find-pointer`) rings the mouse pointer. Super+Ctrl+1..9 is a second shortcut for workspace N. picom animates every window's geometry change for 0.2 s (last rule in picom.conf). Written and compiled; the pointer part (Super+z, the crosshair below) is tried on screen, the monitor frame and Super+Ctrl+N not confirmed.
- Layouts (2026-11-28, tried and working): Tall is the default; `Dev` (Super+D) is the editor on top at 70% and a terminal below at 30%, second in the Super+Space cycle. Super+F and Super+Ctrl+F are full screen switches (a second press returns to the layout you were in; Ctrl also hides/shows the bar) built with `toggleLayouts`; Full is not in the cycle.
- Keyboard mouse keys (2026-11-28): `kbd-mouse-watch` (autostart.sh, only if `xinput` is installed; `xinput` installed by hand) reads raw motion events with `xinput test-xi2 --root` and, when the NEO ERGO keyboard's own "Mouse" device moves the pointer, runs `monitor-flash --follow`: a pink crosshair across all monitors (four arms, an empty 28 px square at the pointer) that follows the pointer and fades 0.4 s after it stops. The trackball never triggers it. Tried on screen and responsive; the look is still being tuned.
- ibus (2026-11-28): its panel had piled up about 30 "English (UK)" popup windows at the top left (nobody closes them under xmonad). `ibus restart` cleared them; the systray icon stays on (`show-icon-on-systray true`). The popups can come back. `GTK_IM_MODULE=ibus` is still set; dropping ibus is an open option (one `gb` layout only).
- xmonad: action catalog in xmonad.hs, shortcuts in ~/.xmonad/keys.conf,
  custom actions in ~/.xmonad/actions.conf. `keys-editor` edits them and
  `keybinds` (Super+F1 or Super+/) lists them.
- Polybar: one floating pill bar per monitor (rounded ends, pink border), launched by xmonad (launch-bars.sh). Modules:
  workspaces, window title, Wi-Fi, CPU, memory, battery script, date.
- picom (glx, vsync): rounded windows (14 px), blur and slide animation for the dropdown terminal.
- Dropdown terminal: alacritty (class dropterm) with tmux session `drop`,
  toggled by Super+Ctrl+T; it hides before rofi, Super+Enter and Super+E.
- WezTerm (2026-11-26): the nightly `.deb` for Ubuntu 26.04 from github.com/wezterm/wezterm/releases (the last stable release is from February 2024; sha256 checked; no apt repo, so updates are a new download by hand; one package, no new dependencies). Config in the existing dotfiles package `wezterm` (Catppuccin Mocha with the pink cursor and selection, Shift/Ctrl+Enter CSI u keys); `~/.config/wezterm/local.lua` (not in the repo) sets the font size 10.5. It registers itself as an `x-terminal-emulator` alternative; the link still points to terminator. Not tried on screen yet.
- Orca (2026-11-26), github.com/stablyai/orca (MIT): a desktop app that runs Claude Code and other agents side by side, each in its own git worktree. The `.deb` v1.4.278 (sha512 checked against the project's `latest-linux.yml`; no apt repo, so updates are a new download by hand). It put in `/opt/Orca` (729 MB), the link `/usr/bin/orca-ide`, a desktop entry and icons, and brought one new package, `at-spi2-core`; its other dependencies (`xdotool`, `xclip`, `xvfb`, `python3-gi`) were here before and stay. No Orca data existed before the install; it appears on the first run (expected in `~/.config/Orca`), and it makes git worktrees inside the repos it is used on. Not run yet. It depends on `xdotool`, so check what it does in the live X session before trusting it there. Remove it with `scripts/uninstall-orca.sh` (dry run by default; `--yes`, and `--data` for its user data).
- Other terminals (2026-11-26), to try beside Alacritty (still the default; nothing launches them yet): kitty 0.45 and Ghostty 1.3, both from Ubuntu's own repos (no snap, no Flatpak; installed with `--no-install-recommends`, 5 packages, about 60 MB). Dotfiles packages `kitty` and `ghostty`, with the same Catppuccin Mocha and pink accent, JetBrainsMono Nerd Font 10.5, beam cursor, no decorations, 0.95 opacity and the Shift/Ctrl+Enter CSI u bindings as `alacritty.toml`. A per-machine file is optional in both (`local.conf`, `local`). The configs parse without errors; not tried on screen yet, and no dropdown terminal for them.
- Shutdown (2026-10-21): `system/etc/systemd/logind.conf.d/zz-inhibit-delay.conf` (installed in /etc/systemd/logind.conf.d) sets `InhibitDelayMaxSec=5`; with the CI VM running, shutdown from the login screen waited 30 s for libvirtd's inhibitor. Active from the next boot; the faster shutdown is not timed yet.
- Lock: i3lock through `lock-screen`, by hand with Super+L only. There is no automatic
  lock any more (xss-lock was removed on 2026-10-07: it locked on every lid close).
  The monitor still turns off after 5 minutes of inactivity (DPMS), without a password.
- Theme: Catppuccin Mocha with a pink accent in GTK (interface font Inter 10, since 2026-12-06), Qt, rofi, dunst, CopyQ,
  alacritty, tmux, Neovim, Polybar; Papirus-Dark icons.
- Apps: Claude Desktop 2.42 (Linux beta, Anthropic's apt repo, installed 2026-10-17 without its recommends except QEMU/OVMF/virtiofsd for the Cowork tab; no gnome-keyring, so it may ask to sign in at each launch; `zeke` is in the `kvm` group (log out and in once for Cowork); not signed in or tried yet), Brave (default browser), Firefox (Mozilla's apt repo, `/etc/apt/sources.list.d/mozilla.sources`, 2026-11-06; the snap profile was lost when snapd was purged, the profile in ~/.config/mozilla is the older Fedora-era one), Chromium 157 (the project's own snapshot at the Stable commit; `chromium-update` installs it in ~/.local/opt/chromium, `chromium-update.timer` Mon and Thu 12:00, AppArmor profile `system/etc/apparmor.d/chromium-cft`; profile ~/.config/google-chrome-for-testing), Thunar, Atril, Neovim 0.12.6 (official tarball in ~/.local/nvim-linux-x86_64, linked as ~/.local/bin/nvim, installed 2026-11-04, updates by hand from github.com/neovim/neovim/releases; apt's 0.11.6 stays in /usr/bin as a fallback; LazyVim; Java/Spring Boot/Gradle set up for the task-manager challenge: jdtls with the Lombok agent, kulala for `.http` files, vim-dadbod for PostgreSQL with `postgresql-client`, edgy panels, `.njk` as htmldjango; no AI plugins on purpose; jdtls prints a Gradle-wrapper warning in `:messages` but imports fine; `spring-boot.nvim` not added yet, it can be now),
  ONLYOFFICE Desktop Editors 10.0.0 (2026-11-01, .deb from github.com/ONLYOFFICE/DesktopEditors/releases, no apt repo so updates are manual; not Flatpak), Mousepad (default for text files, Catppuccin Mocha colours), micro
  (terminal editor with normal shortcuts), CopyQ,
  KDE Connect and scrcpy for the phone, simple-scan.

## Web apps
- `webapp` (own repo github.com/zekefarioli-arch/webapps, cloned in
  ~/Zeke_projects/webapps, linked into ~/.local/bin by its install.sh) makes a
  site an app with Brave: `--app` in one shared profile, or `--panel` with its
  own profile and the Claude side panel. `--password-store=basic`, so the
  keyring never asks for a password.
- My apps are the list webapps/.config/webapps/apps.conf (stow package, linked
  as ~/.config/webapps/apps.conf); `webapp sync` writes their launchers in
  ~/.local/share/applications. Apps: YouTube (app), WhatsApp, Google Messages and
  Find a job (panel). Find a job is driven by `findajob` (own repo findajob-login, in
  ~/Zeke_projects, Playwright on Brave): `findajob setup` saves the One Login email and
  password once in ~/.config/findajob/credentials (mode 600), and the SMS code comes from
  the last-otp file that otp-to-clipboard writes; Super+G opens it. Google Calendar is its own script, bin/google-calendar.
- xmonad.hs WebAppCrop pushes Brave's tab strip and toolbar out of sight for
  `WebPanel-*` windows (`webappChromePx`); the Claude extension must be
  installed once per panel profile (`webapp extensions <id>`).

## Calendar
- Click on the bar's date: `mini-calendar` (GTK) with Google Calendar events
  from secret iCal addresses in ~/.config/mini-calendar/ics-url (private,
  mode 600, never in the repo) and an "Ask Claude…" box (headless Claude Code
  with the Google Calendar connector).
- Super+Shift+C: Google Calendar in its own Brave profile (tiled; WebPanel-calendar)
  (~/.local/share/calendar-app) with the Claude extension (Ctrl+E).
  Super+Ctrl+C: that profile's extensions and theme.

## Printing and scanning
- CUPS with two queues; cups-browsed is disabled.
  - Brother_MFC_L2700DN (default): driverless IPP, two-sided.
  - Canon_iX6800: through the CUPS server it is plugged into (USB).
  - Addresses are not in the repo: ~/.config/printers.env (BROTHER, SERVER).
- Scanner: Brother MFC-L2700DN through sane-airscan (WSD), pinned in
  /etc/sane.d/airscan.conf. Setup: scripts/setup-printers.sh.

## Claude Code
- `machine` (bin/.local/bin/machine, linked in ~/.local/bin): name label for `claude-new` (now `zeke-ryzen9-desktop`), and `machine ip N` to choose a fixed address; its private list of taken numbers is
  home-infra/config/machine-network.conf, linked as ~/.config/machine/network.conf. The router reservation (`.23`) is made.
- The session tools live in their own repo, github.com/zekefarioli-arch/claude-tools
  (cloned in ~/Zeke_projects/claude-tools, linked into ~/.local/bin by its
  install.sh): `claude-new` (sessions named <path>_NNN@<machine>, path = the
  folder from ~ with dashes, machine = first 4 of /etc/machine-id or the text of
  ~/.config/claude-new/machine), `claude-pick` (rofi launcher on Super+a: folders,
  sessions, context usage, handoff from 50%, git marks) and `claude-fresh`
  (updates the project from GitHub before a session when it is only behind and
  clean). How to use them: docs/SESSIONS.md here, and the repo's README.
- `pc-admin` (repo ~/Zeke_projects/pc-admin, linked in ~/.local/bin, 2026-10-29): numbered session for fixing the computer, with dotfiles and home-infra added (`--add-dir`); tested with a fake claude, not yet in a real session.
- `claude/.config/claude-tools/repos` lists the extra repos `claude-fresh`
  updates when Claude is opened in ~ (~/dotfiles and claude-tools are implicit).
- ~/CLAUDE.md (dotfiles package `claude`) holds the standing instructions and
  imports ~/.claude/STATE.local.md, a per-machine symlink to this file (the
  Ryzen 9 desktop) or to another machine's own state file; the link is not in the repo.
  Claude's own memory is in ~/.claude/projects/-home-zeke/memory/.

## In progress
Making Claude Code sessions easy to launch and share between the Ryzen 9 desktop and the Arch desktop, one
step at a time (I decide each step). Steps 1 to 7 are done; the open ideas (8a to 8f: Arch dotfiles up to
date, sharing sessions, ssh hardening, tmux sessions, ephemeral CI VMs) and the full list are in
[ROADMAP.md](ROADMAP.md), which holds the plan; read it when the work touches them.

## Pending
The full list is in [PENDING.md](PENDING.md); read it before proposing new work. The ones that matter most:
- ssh passwords are still on and /etc/sudoers.d/zeke-nopasswd is still there (also a stray one on the Arch desktop).
- The backup on hs-gateway (~/migration-2026-10-16, holds private keys) is still to delete.
- CI VM trust: user `ci` is root inside the VM and its network reaches the LAN; fine for my own repos only.
- Hyprland (user `zeke-hypr`, and a config in ~/.config/hypr): not tried on screen yet.
- Firmware: BIOS 1.54 and Secure Boot updates (`sudo fwupdmgr update`, charger plugged in).

## Known issues
- CopyQ's tray icon can be missing after a login if CopyQ starts before Polybar's tray; `copyq exit; copyq --start-server &` brings it back.
- picom died once without a trace (no log, no core dump) and was started again
  by hand; if blur or the dropdown animation stop working, check
  `pgrep -x picom` and start it with `picom &` (autostart.sh only does it at login).
- A web app window opened before an `xmonad --restart` can stay unmanaged (no
  workspace, missing from Super+Tab); close it and open it again from rofi.
- The dropdown terminal does not hide by itself when it loses the focus
  (nsHideOnFocusLoss has no effect); it hides on the shortcuts listed above.
- The local DNS (router) fails to resolve some hosts, such as
  download.brother.com; resolve through another DNS if a download fails.
