# Changelog

What changed on the system, newest first, one line per change that matters
to me. Commit messages have the details (`git log`); this file is the summary
I can read in a minute. Add a line in the same commit as the change.

## 2026-12-29
- `fotos` (the phone's camera folder in PCManFM, through KDE Connect) is in the dotfiles now. It no longer keeps the terminal busy until the window closes, and it says so when the phone cannot be reached. The phone's id moved to `~/.config/fotos/device`, outside the repo.
- Folders open in PCManFM by default (`mimeapps.list`).

## 2026-12-25
- tmux now passes hyperlinks (OSC 8) to Alacritty, so file paths and URLs printed by Claude Code can be underlined and Ctrl+clicked (Ctrl+Shift+clicked, with tmux's mouse on). Not confirmed on screen yet.
- Alacritty has a path hint: Ctrl+click (Ctrl+Shift+click inside tmux) or Ctrl+Shift+O opens a file path shown on screen with its default app, through `zk-open-path`. Not confirmed on screen yet.

## 2026-12-19
- The tray has the volume icon again (`pasystray`) and the KDE Connect status icon (`kdeconnect-indicator`) at every xmonad start. Sunshine no longer starts at login; start it by hand when I want to stream.

## 2026-12-16
- Network now shows only in the tray (`nm-applet`): the `wlan` and `eth` modules left the bar. `pasystray` no longer starts, since the bar already has the volume (use `pavucontrol` for the output). The click on the old wlan module (`net-info`) is gone; `nm-applet` shows the details.
- The tray icons (Claude Code, bluetooth, CopyQ, KDE Connect) sit on one contiguous grey strip (`surface1`, Mocha) so they stand out on the bar.
- KDE Connect SMS and other Kirigami apps now use Catppuccin Mocha Pink: `~/.config/kdeglobals` holds the KDE colour scheme (Kvantum alone does not reach them). Restart the app to see it.

## 2026-12-11
- `zk-upgrade` also updates WezTerm (the nightly `.deb`; it keeps the previous one to go back to) and Sunshine (the LizardByte `.deb`; it does not restart the service). Both check the release's sha256 first.
- New `zk-upgrade`: one command for `apt update && upgrade` plus the programs installed by hand, `agy` and Neovim for now (`--check` only compares). Neovim comes from the official tarball with its sha256 checked and the old copy kept in `.old`; a minor jump (0.12 to 0.13) asks first.

## 2026-12-06
- New `zk-wallpaper` (Super+u): a wallpaper of its own on each monitor, chosen in rofi with thumbnails (or random); the choice is kept between logins. `autostart.sh` runs it instead of the fixed feh line. From now on the programs I write for myself start with `zk-` (the ones that exist keep their names).
- Win+A "Go to the running session" now brings forward the terminal window that already shows it (`xdotool windowactivate`) instead of opening a second window on the same tmux session; it opens a window only if none is attached here. Repo claude-tools.
- Win+A: a new session or a handoff over a live one asks before ending it, and after a handoff the old session moves to `~/.claude/projects-archive/` and leaves the menu; archived sessions are deleted after 30 days (`claude-pick` does it at start). A session touched in the last 10 minutes is not archived.
- Win+A (`claude-pick`) and the status line now judge the context in tokens on the real 1M window: yellow from 100k, "refresh?" from 150k, and each row shows the count (`16% 157k`). Before they assumed a 200k window, so the percentages were 5 times too high.
- `docs/STATE.md` cut from 20 KB to 5 KB so Claude's sessions start with more free context (it is loaded into every session); the full text moved unchanged to `docs/STATE-DETAILS.md`, which is read only when needed. `~/CLAUDE.md` says so.
- The GTK interface font is Inter 10 now (was Noto Sans 10): `gtk-3.0`, `gtk-4.0`, `.gtkrc-2.0` and the gsettings line in `scripts/install-themes.sh`. `fonts-inter` was already installed. Takes effect at the next login for running apps.

## 2026-11-28
- New layout `Dev` (Super+D): the editor on top with 70% of the screen height and a terminal below with 30%; it is also second in the Super+Space cycle. Super+F and Super+Ctrl+F are now switches: they go full screen over the current layout and a second press returns to it (before, Super+F jumped to Full and the way back was cycling). Super+Ctrl+F also hides and shows the bar. From full screen, Super+Space (and Super+Ctrl+Tab) and Super+D leave it first and then change layout; Full is no longer in the Super+Space cycle, the switch is the way to it. Needs `xmonad --restart`.
- Tall is the default layout now (it was F1Layout, which is second; Super+Space cycles to it): one window fills the screen and two sit in two full-height columns. Super+Shift+Space resets to Tall. Needs `xmonad --restart`.
- Moving the pointer with the keyboard's mouse keys shows a pink crosshair across all monitors, with an empty square around the pointer, that follows it and fades out when it stops (`kbd-mouse-watch` + `monitor-flash --follow`). Needs `xinput` (apt). Only the NEO ERGO's mouse device triggers it, not the trackball.
- ibus's panel left about 30 stuck "English (UK)" popups on the screen; restarted ibus to clear them (the tray icon stays).
- Super+z shows where the mouse is: a pink target (a ring closing in on the pointer and a thin cross through it, edge to edge) (`find-pointer`, runs `monitor-flash --find`). Needs `xmonad --restart`.
- Changing the focused monitor (Super+s, Super+Shift+, and ., the focus-monitor-N and move-to-monitor actions) now frames the new monitor in pink for a fraction of a second (`monitor-flash`, GTK window that lets clicks through, needs picom) and puts the pointer in the centre of the focused window and a ring closes in on it with the frame, so focus-follows-mouse cannot pull the focus back. Needs `xmonad --restart`; not seen on screen yet.
- Super+s also focuses the next monitor (second shortcut of `focus-next-monitor`; it already cycled 1 -> 2 -> 3 -> 1 with Super+Shift+.).
- picom: windows glide (0.2 s) when their position or size changes, so a workspace moved to another monitor slides; it also animates tiling reflow. One rule at the end of `rules` in picom.conf; delete it to turn it off.
- Super+Ctrl+1..9 also go to workspace N (second shortcut of `view-workspace-N` in keys.conf; same `greedyView`, so the workspace comes to the focused monitor and swaps with the other one if it was visible there). Needs `xmonad --restart`.

## 2026-11-26
- Orca (stablyai/orca v1.4.278, .deb, checksum checked) installed to try with Claude Code, with `scripts/uninstall-orca.sh` ready to remove it (dry run by default). Not run yet.
- WezTerm installed (nightly .deb for Ubuntu 26.04, checksum checked) and its existing config matched to Alacritty: pink cursor and selection, the Shift/Ctrl+Enter keys, and a per-machine `local.lua` for the font size.
- kitty and Ghostty installed from Ubuntu's repos (apt, no snap or Flatpak) with their own configs in the dotfiles (`kitty`, `ghostty` packages), in the same Catppuccin Mocha and pink look as Alacritty. Alacritty stays the default; nothing launches them yet.

## 2026-11-12
- Android SDK and emulator from the command-line tools (no Android Studio) in ~/Android/Sdk, with a Pixel 8 / Android 17 virtual device `horarium-api37`, to build and see Horarium on this desktop.
- Second Android virtual device `horarium-play` with Play Store and Google Maps (to test Horarium's "Find on a map" and sign in to Google), and the PC keyboard turned on in both emulators.

## 2026-11-04
- Neovim opens from rofi in its own Alacritty window with Maple Mono NF (v7.9 from github.com/subframe7536/maple-font, 4 styles in ~/.local/share/fonts/MapleMonoNF, checksum checked): new `nvim-font` script and a `nvim.desktop` override. Other terminals keep JetBrainsMono. Tried first: Inter (dropped: proportional, gaps after i, l and t) and IBM Plex Mono (installed from apt as `fonts-ibm-plex`, no Nerd Font icons). `fonts-inter` and `fonts-ibm-plex` are still installed, unused.
- Neovim's jdtls re-reads `build.gradle` on save (`updateBuildConfiguration = "automatic"`); before, new dependencies showed as unresolved until `:JdtUpdateConfig`. `plugins/java.lua` was not linked by Stow until now, so none of its settings (organize imports on save, test-friendly completion) had been applied.
- Neovim shows whitespace by default (spaces as `·`, tabs as `»`, trailing spaces as `•`); `<leader>uW` toggles it. Alacritty font size on this desktop raised from 8.5 to 10.5 (`~/.config/alacritty/local.toml`, not in the repo).
- Neovim updated from apt's 0.11.6 to 0.12.6 (official tarball in ~/.local, checksum checked against GitHub's digest). The `refactoring.nvim` extra, which warned at every start, now loads.
- Neovim set up for Java/Spring Boot work: LazyVim extras `util.rest` (kulala, `.http` files), `lang.sql` (vim-dadbod, with `postgresql-client` installed), `ui.edgy`, `editor.dial`, `ui.mini-indentscope`; new `plugins/java.lua` (jdtls settings for Gradle and JUnit/Mockito/MockMvc completion) and `.njk` files as htmldjango. No AI plugins.

## 2026-11-03
- The automatic timezone (`90-auto-timezone`) no longer follows a Proton VPN: connecting to Argentina had switched the clock to Buenos Aires. It does nothing for `pvpn-*` interfaces or while a `pvpn-*` WireGuard connection is active; 5 new tests. Timezone set back to Europe/London by hand.
- `protonvpn-conf` published as a public repo (github.com/zekefarioli-arch/protonvpn-conf) with a README in my voice, screenshots of the rofi menu and a licence (MIT). The menu window is wider so the services column is not cut off; it opens at once and refreshes the loads in the background.
- ProtonVPN without the Proton app: `wireguard-tools` plus a new tool `protonvpn-conf` (own repo) that reads server loads from my account page and connects with `up`/`down` through NetworkManager. Tried with AR#73 (tunnel up, LAN direct, `down` restored the route). Super+y opens its rofi menu (country, then servers by load); needs `xmonad --restart`. One config added to the Proton account (`zeke-ryzen9-desktop-AR73`); a first attempt that lost its key was revoked.

## 2026-11-06
- Chromium 157 installed without snap or a repo: the Chromium project's own snapshot closest to (not newer than) the Stable commit, unpacked in ~/.local/opt/chromium by `chromium-update`, run as `chromium` (also in rofi), Chromium branding. Profile ~/.config/chromium, so logins persist. A user timer (`chromium-update.timer`, Mon and Thu 12:00, catches up after being off) keeps it current; AppArmor profile `chromium-cft` for its sandbox. Google's Chrome for Testing was tried first and dropped (Chrome logo and tray icon).
- snap removed from this desktop (firefox, chromium, cups, their runtimes and snapd itself). Firefox 159 now comes from Mozilla's apt repo; Chromium is gone (Brave is the browser); printing uses the apt CUPS, which already served both queues. `/etc/apt/preferences.d/no-snap` keeps snapd from coming back. The snap Firefox profile (977 MB) was deleted with snapd's purge before it was migrated. The dead remmina PPA source was removed (remmina 1.4.43 comes from Ubuntu).

## 2026-11-01
- ONLYOFFICE Desktop Editors 10.0.0 installed (official .deb from GitHub, no recommends; pulled in 4 small font packages).

## 2026-10-30
- Sunshine 2026.914 installed (LizardByte .deb for Ubuntu 26.04, 3 packages) to stream this desktop to Moonlight; started by autostart.sh. Its ports are open in ufw from the LAN only (192.168.0.0/24).
- xmonad wallpaper: a different image on each monitor (dark-forest on the left, dark-waves on the right), set by feh in autostart.sh.

## 2026-10-29
- STATE.md went from 289 to about 129 lines: "In progress" moved to docs/ROADMAP.md and "Pending" to docs/PENDING.md (STATE keeps a pointer and the five most important pending items). It is loaded in every session, so this saves context.
- New `pc-admin` (repo in ~/Zeke_projects/pc-admin, linked in ~/.local/bin): starts a numbered session there with ~/dotfiles and home-infra added, to fix the computer and do light chores on other projects.
- Hyprland (config in ~/.config/hypr of `zeke`): removed the autogenerated warning, layout `gb`, both monitors with their own refresh rate (DP-1 74.92 Hz) and VRR on, wofi on Super+R. kitty and wofi still to install (sudo).

## 2026-10-26
- `agy` now asks which model to use when a conversation starts (numbered list from `agy models`, Enter = Gemini 3.8 Flash Medium, `q` cancels) and keeps it for that conversation (`bash/.bashrc.d/agy.sh`): its own default, Gemini 4 Argon, has a separate weekly quota that ran out on 2026-10-26 without anyone choosing it. No question with `--model`, `AGY_MODEL=<id>`, `-p/--print` or when stdin/stdout is not a terminal; `command agy` skips it.

## 2026-10-21
- State file: this desktop has 32 GB of RAM (2 x 16 GB DDR5 at 6000 MT/s), not the 14 GiB written before.
- Shutdown from the login screen no longer waits 30 s: logind waited for libvirtd's shutdown inhibitor (held while the CI VM runs, released only after the wait) up to `InhibitDelayMaxSec=30` (set by unattended-upgrades); now 5 s (`system/etc/systemd/logind.conf.d/zz-inhibit-delay.conf`, active from the next boot).

## 2026-10-20
- The `appia` MCP no longer fails silently in `~`, `/` or a folder that is not a git repository: it answers with a "not active here" message that Claude reads at once (repo code-index-mcp, `bin/appia-mcp`).
- This desktop's MAC is in the router's NestNetController group `workstations` (never cut), so the night internet cut no longer leaves it offline.

## 2026-10-19
- Login screen: the power menu (and any popup) had round corners drawn inside a square window, because the greeter has no compositor. A flat-menu gtk.css (`system/etc/lightdm/greeter-gtk.css`, installed in /var/lib/lightdm/.config/gtk-3.0/) removes the radius and shadow, like ~/.config/gtk-3.0/gtk.css does in the session. Not seen on screen yet.
- Idea noted in STATE.md (8f), nothing built: ephemeral CI VMs with a small supervisor, tried first on the Ryzen 9 and moved to the media server later.

## 2026-10-18
- Rule for the router (hs-gateway) loosened again at my request: light services and containers with limits may run there while it has spare capacity; CI runners, build jobs, untrusted code and changes to its firewall or existing Docker setup stay off limits. DECISIONS.md has the entry.
- Podman (rootless, with podman-compose) and Rust (rustup, in ~/.cargo) installed for the ia_general_workflow_improvement projects; decision in that repo's docs/decisiones.md.
- The code index MCP is now called `appia` (was `ia01`; command `appia-mcp`, tools `mcp__appia__*`); the other four planned projects got Roman names too (tabularium, tollbooth, augur, legatus). `listar_simbolos` now explains its `path` argument and errors.
- MCP server `ia01` (code index: symbol search, definitions, callers) registered in Claude Code and agy; runs in Podman through `ia01-mcp`. Repo: zekefarioli-arch/code-index-mcp (private).
- Ryzen 9 desktop only: the root volume was extended from 100 GB to 300 GB (`lvextend -r`, online): it was at 86% because the Ubuntu installer had used only 100 GB of the 931 GB disk. Use went from 86% to 29%; about 628 GB remain unassigned.
- Ryzen 9 desktop: Super+C (`ci-status`) shows the CI runners of the VM and the memory each one takes (processes, file cache, peak), plus the runs waiting on GitHub and, as the last line in the pink accent, the total memory the VM takes on this computer with its share of RAM. `~/.xmonad/actions.conf` was a loose copy instead of a link to this repo; it is linked again.
- Super+Q now recompiles first and restarts xmonad only if it compiled (`xmonad-reload`): "xmonad configuration reloaded" on success; on a mistake in xmonad.hs it does not restart, copies the error to the clipboard and shows it in a floating window with the lines around it and a hint. Before, a mistake was silently ignored and xmonad restarted with the old binary.
- CI VM: a timer inside it (`ci-trim-memory`, every minute, only when no job runs and the load of the last minute is low, about 2 minutes after the last job) drops the disk cache and compacts memory so the VM gives its unused RAM back to this desktop; before, it kept about 5 GiB after a job although it used 1.4 GiB inside. Files in `system/ci-vm/`.
- `ci-status` (Super+C) now also gives the CI VM's unused memory back, on the spot, when no runner is working and GitHub has nothing waiting or running, and reports how much came back; with a queue it leaves the memory alone and says so. `ci-status --no-trim` only looks.
- Last review of the CI-memory work fixed: a failing `pgrep` no longer counts as "no job" in the VM script, runs just triggered count as waiting, the "asking" notification stays until replaced and only one give-back runs at a time, a vanished VM is not reported as a win. Details in DECISIONS.md.

## 2026-10-17
- The CI VM on the Ryzen 9 now returns the memory it frees to the host (free page reporting): idle it holds about 1.6 GiB instead of 5.7, which was 74% of the machine's memory. One restart of the VM; the runners reconnected by themselves. Details in home-infra.
- New private repo `fullstack-blueprint` (decisions extracted from mock-oclock and due-card, backend selection with Java and Elixir first, stacks, generator, skill) and a model routing for it and for frontend-kit: seven agents (`fb-*`, `fk-*`) that carry their own model (haiku for mechanical work, sonnet for building, opus for architecture and design), changed in one `models.conf` per kit. Installed on the ThinkPad with each kit's `install.sh` (links into `~/.local/bin`, `~/.claude/skills` and `~/.claude/agents`).
- The CI runner VM also serves the private repo `due-card` (a second runner; its `ci.yml` reads `CI_RUNS_ON` like `mock-oclock`'s, ADR 0028 there). The two runners share a lock so one job runs at a time in the VM. Details in home-infra (`runbooks/ci-runner.md`).
- Fix: xmonad said "unknown action: show-ip" after the Super+I commit, because actions.conf named the action `custom-show-the-network-ip-address-and-name-of-` (an auto-generated name) while keys.conf used `show-ip`. The action is now called `show-ip`, like the other custom actions.
- CI runner for the private repo `mock-oclock` in a KVM virtual machine on the Ryzen 9 desktop (Ubuntu Server 26.04, 6 vCPU, 6 GB), because the free GitHub Actions minutes ran out. The repository variable `CI_RUNS_ON` (pull request 82 of that repo) switches the CI jobs between it and GitHub's runners; all five passed on it. Two always-on, password-protected web panels on the Ryzen show the runner's current step and the VM's load (nginx proxy, ufw open to the home network only). Details, with addresses, in home-infra (`runbooks/ci-runner.md`).
- Alacritty font size is now per machine: `size` left alacritty.toml, which imports ~/.config/alacritty/local.toml (not in the repo; 11.0 on the ThinkPad, 8.5 on the Ryzen 9). The shared 8.5 made the ThinkPad's letters too small after a pull.
- New docs/STATE-thinkpad.md for the ThinkPad (Fedora 44 on its 256 GB disk, hostname `zeke-thinkpad-x13`, address changed in the router), because STATE.md now describes the Ryzen 9 desktop; ~/.claude/STATE.local.md on the laptop points to it, and ~/CLAUDE.md says which file belongs to which machine.

- Claude Desktop (Linux beta) installed from Anthropic's apt repository, lean (no gnome-keyring) but with QEMU/OVMF/virtiofsd (24 packages) for its Cowork tab and for the CI virtual machines later; `zeke` joined the `kvm` group; added to ubuntu-post-install.sh.
- Super+I (`show-ip`) shows the home-network IP and the machine's name in a notification: `net-info` now ends with a `Host` line.
- The 1 TB disk now runs in the Ryzen 9 desktop: hostname and `claude-new` label are `zeke-ryzen9-desktop` (were `zeke-thinkpad` / `temp-zeke-thinkpad`). Fixed address `.23`: reservation added in the router by hand and the desktop renewed onto it (it was `.140` by DHCP, inside the pool).
- Login screen: Catppuccin wallpaper in the LightDM greeter (login box moved up to 33%), and the post-install script copies the theme and cursor to /usr/share because the greeter cannot read ~. Neovim plugins updated (lazy-lock.json).
- Hyprland 0.53.3 installed next to xmonad (waybar, hyprlock, hyprpaper, grim, slurp, wl-clipboard, cliphist, xdg-desktop-portal-hyprland) to try it in a separate admin user `zeke-hypr`; its config is a stow package `hypr` on the branch `hyprland` of that user's clone of dotfiles. `zeke` and xmonad are untouched.
- CopyQ now stores screenshots and other images: Ubuntu ships the image plugin in `copyq-plugins` (added to ubuntu-post-install.sh). Its tray icon also showed up in Polybar after restarting CopyQ (it had missed the bar, probably because the bar was relaunched after CopyQ started); it may be missing again after a login if CopyQ starts before the bar.
- Antigravity is back: IDE from Google's tarball in ~/.local/opt/antigravity-ide and the CLI `agy` from Google's installer (checksum verified; I removed the PATH lines it added to .bashrc, .bash_profile and .profile). The IDE needs an AppArmor profile to start (system/etc/apparmor.d/antigravity-ide).
- New `machine` tool: `machine status`, `machine name NAME [--hostname]` and `machine ip N` (picks the last byte of a fixed address, refuses numbers taken by the house or inside the DHCP pool, checks it is free and prints the router command; it never writes to the router). This laptop's session label is now `temp-zeke-thinkpad` because its disk will move to the new desktop.
- Terminal font size 11 -> 8.5 (the laptop screen is 166 ppp at 96 dpi, so 11 looked huge).
- Ubuntu: the brightness keys needed a udev rule (system/etc/udev/rules.d/90-brightnessctl.rules) and the `video` group; log out and in once to use them.
- The bar vanished after a login once; launch-bars.sh now logs polybar's output to $XDG_RUNTIME_DIR/polybar.log so the cause shows if it happens again.
- The laptop runs Ubuntu 26.04 LTS instead of Fedora 44: packages installed with scripts/ubuntu-post-install.sh, home and settings restored from the backup on the gateway, NetworkManager manages Wi-Fi, printers, scanner, `wg-home` VPN, `findajob`, xmonad (0.18.0), polybar and picom checked. See DECISIONS.md.

## 2026-10-16
- Rule for the router (hs-gateway) loosened at my request: Claude may write files in my home directory there when I ask for it (the migration backup); services, CI, containers and its firewall or Docker setup stay off limits. DECISIONS.md has the entry.
- Planning the move of the laptop from Fedora 44 to Ubuntu Server 26.04 LTS: docs/UBUNTU-MIGRATION.md has the install steps, the Fedora-to-Ubuntu package map (checked against the Ubuntu index), what to restore and the risks, and scripts/ubuntu-post-install.sh installs it all (checked, not yet run). `findajob-login` is now a private GitLab project and a backup of /home and of the system files is on the gateway.

## 2026-10-14
- Decision recorded (nothing installed): the CI runner will live in a Debian VM on the new Ryzen desktop, whose host stays Fedora for work. See DECISIONS.md.
- Decision recorded (nothing installed): pipelines for private repos spend fewer GitHub minutes first, and any self-hosted runner goes on a dedicated machine in an ephemeral, limited container, never on the router. See DECISIONS.md.

## 2026-10-13
- Find a job (jobs.service.gov.uk, GOV.UK One Login): `findajob` (repo findajob-login) signs in with a saved password and types the SMS code by itself; Super+G opens it, and it is the `find-a-job` panel app (Claude side panel). otp-to-clipboard also writes the last code and its time to $XDG_RUNTIME_DIR/last-otp, and dunst runs it for SMS shown by the Google Messages web app as well as by KDE Connect.
- Laptop disk replaced by a 1 TB NVMe. The old layout was copied, then the btrfs partition (p3) was grown to the end of the disk with sfdisk and `btrfs filesystem resize max /`, online: 929 GB, 912 GB free, no disk errors.

## 2026-10-12
- Arch desktop: Gemini from Claude Code sessions through the Antigravity CLI `agy` (Google AI Pro plan, headless), with the Gemini CLI and an AI Studio API key as fallback; the user skill `gemini` in the `claude` package explains both (second reader, blind solves, second opinions).

## 2026-10-10
- Super+O toggles the WireGuard VPN to the house (`home-vpn`, NetworkManager connection `wg-home`, split tunnel: only the home subnets) with a notification. Tested from the phone's hotspot: the home servers answer, and git pushes to the hub.
- Bar window title: known apps (Brave, web apps, terminals, code, Thunar) show only the window title without the class or Brave's " - Brave" suffix; terminals and web apps got their own icons. Other windows keep "class - title".
- Bar window title: web apps (WebPanel-*) show only the page title, without the internal class name, and titles are cut at 32 characters instead of 45, because a long title (Google Calendar) ran into the right-hand modules of the pill-shaped bar.
- Battery module: the time next to the percentage now has a plug icon instead of a second battery icon (red crossed-out plug while discharging, green plug while charging), because the old end-of-line battery looked like the level icon.
- Rounder look: Polybar is a floating pill (margins, fully round ends, pink border all round), picom rounds windows to 14 px (not the bar, fullscreen or the screenshot selector), rofi and dunst radii raised to 18-22 px. Polybar cannot round single modules, so there are no per-module pills.

## 2026-10-08
- Polybar: the bar's screen number now reaches xmonad-log.sh through the environment, because polybar 3.7.2 on Arch did not expand ${env:SCREEN:0} in `exec`. This is the real cause of the "current monitor" icon lighting up on both bars.
- Polybar: launch-bars.sh falls back to RandR when Xinerama is inactive (Arch desktop, legacy NVIDIA driver). Before, both bars read screen 0 and the "current monitor" icon lit up or went out on both at once.
- Arch desktop has its own state file, docs/STATE-arch.md, linked as ~/.claude/STATE.local.md there, and ~/CLAUDE.md now links to the shared one, so Claude sessions on Arch know my rules and the machine.
- Polybar battery module: battery-status prints nothing when there is no battery, so the shared bar shows no battery on the Arch desktop.
- Dropdown terminal: slower slide animation (0.35 s to show, 0.45 s to hide, was 0.2 and 0.3), because it looked rough on the Arch desktop.
- Arch desktop now uses the same dotfiles as the laptop (main, stowed with --no-folding): xmonad, polybar, rofi, dunst, GTK/Qt themes, alacritty, tmux, starship. Backups of what was replaced are in ~/.config-backup-2026-10-08 on that machine.
- autostart.sh is shared with the Arch desktop: a machine can skip picom by creating ~/.config/picom/disabled (a local file, not in the repo).
- Arch desktop: Catppuccin Mocha pink login (SDDM) shown on one monitor only, alacritty, micro, scrcpy, android-tools and Papirus installed, ble.sh removed, same Starship prompt and alacritty/tmux files as the laptop, and xmonad there re-arranges the monitors and the bars when one is plugged or unplugged. The Arch-only root script is `system/arch/sddm-setup.sh`; the xmonad changes are on the `arch-local` branch until Arch gets the shared configuration.

## 2026-10-07
- Postponed the encrypted off-site backup (no budget now); the options are in the private repo home-infra.
- Alert for failed nightly backups: each job pings healthchecks.io when it succeeds and the service e-mails me if a ping does not arrive. The details (keys, hosts) are in the private repo home-infra.
- A .gitignore line in each of three repos for the log, browser-session and backup files that were left out of commits (committed and pushed to the hub and to GitHub).
- Committed the uncommitted work of six clones (7 commits) and pushed everything to the hub and to GitHub; one experiment branch went to GitHub only after I took an address of the home network out of its script. A few log and backup files were left out on purpose.
- Nightly backups of the two home servers and of the git hub (restic, crossed between the servers, a restore drill passed). A private repo of the Arch desktop that had no remote now has a third copy in a private GitLab project. Details in home-infra (private).
- All my other own repos are wired to the git hub too (17 in total, on the laptop, the Arch desktop and the router). Three have two commits each that are on the hub but not yet on GitHub.
- Git hub on the home media server: the central copy of my repos, reached over ssh with a restricted `git` user. dotfiles, claude-tools, webapps and home-infra now have `origin` on the hub, with a second push URL on GitHub or GitLab, so one `git push` updates both. Details in home-infra (private).
- `claudio` (claude-tools): claude-pick without a screen, as numbered menus in the terminal; claude-pick falls back to it with no display or no rofi.
- Removed the automatic screen lock (`xss-lock`): it locked on every lid close. Super+L still locks by hand.
- This laptop has a fixed IP (a DHCP reservation in the home router). A dedicated ssh key (not in
  the repo) is authorised on the other machines of the house; ssh-askpass-rofi lets ssh ask for a
  password through rofi when there is no terminal. The network is documented in home-infra (private).
- Session names are now `<path>_NNN@<machine>` (for example
  `Zeke_projects-foo_002@arch`): the path from ~ keeps same-named folders apart
  and the machine only labels, so numbering and "last session" work across
  computers. Old names still count. (claude-tools)
- The Claude tools (`claude-new`, `claude-pick`, `claude-fresh`) moved to the
  public repo claude-tools, and `webapp` to the public repo webapps, both with a
  README and an install.sh for pacman, dnf and apt, so the Arch desktop can use
  them without the Fedora-only parts of the dotfiles. My list of apps is now
  webapps/.config/webapps/apps.conf here, and `webapp sync` writes the launchers.
  `claude-fresh` also updates claude-tools and the repos in
  claude/.config/claude-tools/repos when Claude is opened in ~.
- `claude-fresh`: before Claude starts in a folder, the project is brought up to
  date from GitHub if it is only behind and clean (`git pull --ff-only`); in ~
  it is ~/dotfiles. `claude-pick` marks folders with ↑ not pushed, ✎
  uncommitted, ↓ behind.
- `claude-pick` (Super+a): rofi launcher for Claude Code. Folder first (~ is the
  default, then folders already worked in, then ~/Zeke_projects), then session;
  shows the context usage of each and suggests a new session with a handoff
  from 50%. `claude-new` got `--new` and `--last`.
- Mousepad: the Catppuccin Mocha scheme never loaded (GtkSourceView needs
  `version="1.0"` in the XML), so the current line and the gutter were white.
- GTK popup menus are flat (gtk.css): no rounded box with shadows.
- Panel web apps and Calendar start on a new tab and no longer restore the
  previous session (`webapp fresh`): Brave restored one tab and the launcher
  added another, so WhatsApp asked "use here".
- The toolbar crop of panel web apps works in any tile position (not only at
  the top edge): such windows are stacked below the others.
- Opening a panel web app (or Calendar) that is already running now raises
  its window instead of opening another tab; extra WhatsApp/Messages tabs
  made the site ask "use here".
- Google Messages is a `webapp --panel` app (own profile, Claude side panel);
  it replaces the old brave --app launcher.
- Google Calendar is a tiled `WebPanel-calendar` window like the panel web
  apps (Brave's toolbar pushed off the screen by xmonad) instead of fullscreen.

## 2026-10-06
- picom no longer blurs the screenshot area selector (slop window), so the
  screen stays sharp while choosing the area.
- `webapp add ... --panel`: own Brave profile, tiled window with the Claude side panel (Ctrl+E);
  xmonad pushes Brave's tab strip and toolbar off the screen (WebAppCrop). WhatsApp uses it.
- `webapp`: turn any website into an app window with a rofi launcher (Brave
  `--app`, shared profile, no keyring prompts); google-calendar also skips
  the keyring now; `webapp extensions` opens the shared profile to install
  FireShot (full-page PDF/PNG).
- Mousepad as the default text editor, with Catppuccin Mocha colours (it
  was LibreOffice Writer for plain text).
- micro, a terminal editor with Ctrl+S/C/V shortcuts, Catppuccin Mocha.
- Numbered Claude Code sessions (`claude-new`) and ~/CLAUDE.md.
- Printer addresses moved out of the public repo to ~/.config/printers.env;
  Claude's state file is per machine (~/.claude/STATE.local.md).
- `claude-new` works per folder (`claude-new [folder]`, named <machine>_<folder>_NNN):
  it shows the last session there and asks to continue it or start the next.
- docs/: system state, changelog and decision log.

## 2026-10-05
- Printers: Brother MFC-L2700DN (driverless) and Canon iX6800 (through
  hs-media-srv); Brother scanner in simple-scan through sane-airscan.
- Google Calendar app: own Brave profile, fullscreen, Claude extension;
  Super+Shift+C opens it and Super+Ctrl+C its extensions. Close-window keeps
  only Super+W.
- Mini calendar on the bar's date: own GTK grid, Google Calendar events with
  a pink dot on busy days, "Ask Claude…" box to add or change events.
- Battery script with smoothed time left; colour-coded CPU, memory and
  battery icons; cleaner Wi-Fi module with network details on click.
- Dropdown terminal: translucent with blur, slides in and retracts up.
- Screenshot actions and user-defined custom actions in the shortcut editor;
  Super+L restored for the lock screen.

## 2026-10-04
- Shortcut system: action catalog in xmonad.hs, keys.conf, rofi shortcut
  editor (keys-editor), cheat sheet (keybinds) that runs shortcuts, tests.
- Android integration (KDE Connect, scrcpy, OTP to clipboard), OSD for
  volume and brightness keys, Thunar bookmark for ~/Zeke_projects.
- LazyVim for Java, Erlang, Elixir, TypeScript and front end.
- Alacritty as default and dropdown terminal, starship prompt.
- Fedora post-install script (codecs, VA-API, snapper, power profiles).
- All user-facing text and comments translated to English.

## 2026-10-03
- XMonad and Polybar setup ported to Fedora with one bar per monitor.
- Catppuccin Mocha Pink for GTK, Qt, icons, cursor, rofi, dunst and CopyQ.
- Dropdown terminal with persistent tmux sessions, visible lock screen,
  automatic timezone, XDG folders, Brave and Atril as defaults.

## 2026-01 to 2026-05 (previous machine)
- First XMonad, Polybar and Qtile configs; multi-monitor bar launcher,
  caffeine toggle, per-monitor window titles.
