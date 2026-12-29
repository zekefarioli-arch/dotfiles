# System state

The current state of this machine (the Ryzen 9 desktop), short on purpose: Claude Code
reads this file at the start of every session, so every line costs context. One line per
item here; the full text of each item (versions, checks, how to undo it) is in
[STATE-DETAILS.md](STATE-DETAILS.md), which is NOT loaded by itself: read the item there
when the work touches it. Update both in the same commit as the change. History goes in
CHANGELOG.md, reasons in DECISIONS.md.

_Last updated: 2026-12-29_

## Machine
- Ryzen 9 desktop, hostname `zeke-ryzen9-desktop`, 32 GB RAM (6000 MT/s), 1 TB NVMe (moved from the ThinkPad on 2026-10-17). KVM works. User `zeke`; LightDM starts xmonad.
- Ubuntu 26.04 LTS, kernel 7.0.x, ext4 on LVM (root 300 GB, 628 GB unassigned in `ubuntu-vg`). No snap (purged and pinned). ufw on, ssh from the LAN only.
- Network: wired `eno1`, fixed address `.23` (router reservation), in the NestNetController group `workstations` (the night cut never takes it). Wi-Fi is down. Timezone is automatic (Europe/London).
- Virtualization: KVM and libvirt; one VM `ci-runner` (GitHub Actions runners for `mock-oclock` and `due-card`, 6 vCPU, 6 GB, autostart). Suspend must stay off while it serves CI. Runbook: home-infra `runbooks/ci-runner.md`; `ci-status` is Super+C.
- Sunshine (Moonlight host, `.deb`, manual updates, not started at login: start it by hand), ProtonVPN without the Proton app (`protonvpn-conf`, Super+y), rootless Podman, Android SDK and emulators (~/Android, no Android Studio), MCP code index `appia` (inactive in ~ and non-git folders).

## Desktop
- xmonad (shortcuts in ~/.xmonad/keys.conf, actions in actions.conf, catalog in xmonad.hs; `keybinds` = Super+F1). Layouts: Tall default, `Dev` (Super+D), Super+F / Super+Ctrl+F switch full screen. Monitor focus (Super+s, pink frame, pointer jump), Super+z finds the pointer, keyboard mouse keys show a pink crosshair. Super+Ctrl+N and the monitor frame are not confirmed on screen yet.
- Polybar (floating pill bar per monitor), picom (rounded, blur, 0.2 s geometry animation), dropdown terminal (alacritty + tmux `drop`, Super+Ctrl+T), Catppuccin Mocha with pink accent everywhere (Qt: qt6ct + Kvantum, and `kdeglobals` for Kirigami apps), GTK font Inter 10, Papirus-Dark icons.
- Terminals: Alacritty is the default; WezTerm (nightly `.deb`), kitty and Ghostty are installed to try (not tried on screen). Orca (729 MB, runs agents in git worktrees) is installed to try, not run yet; `scripts/uninstall-orca.sh` removes it.
- Clickable file paths in Alacritty (Ctrl+click, Ctrl+Shift+click in tmux, Ctrl+Shift+O) through `zk-open-path`; not confirmed on screen yet.
- Wallpaper: `zk-wallpaper` (Super+u, one image per monitor, saved in ~/.config/zk-wallpaper). New own programs use the `zk-` prefix.
- Lock is manual (Super+L, i3lock); the monitors turn off after 5 min. ibus popups can pile up (`ibus restart` clears them).
- Apps: Brave (default), Firefox (Mozilla apt), Chromium (own snapshot, `chromium-update.timer`), Neovim 0.12 (manual tarball, LazyVim, Java setup), ONLYOFFICE (manual `.deb`), Claude Desktop (not signed in yet), PCManFM (opens folders by default), Thunar, Atril, Mousepad, micro, CopyQ, KDE Connect (`fotos` opens the phone's photos in PCManFM; phone id in ~/.config/fotos/device, not in the repo), scrcpy.
- Shutdown wait cut to 5 s (`logind.conf.d/zz-inhibit-delay.conf`), not timed yet.

## Web apps, calendar, printing
- `webapp` (repo webapps) makes Brave apps from ~/.config/webapps/apps.conf (YouTube, WhatsApp, Google Messages, Find a job via `findajob`, Super+G). Calendar: `mini-calendar` on the bar's date (secret iCal in ~/.config/mini-calendar/ics-url, never in a repo), Super+Shift+C opens Google Calendar.
- CUPS: Brother_MFC_L2700DN (default, driverless) and Canon_iX6800 (through another CUPS server); scanner through sane-airscan. Addresses in ~/.config/printers.env, setup in scripts/setup-printers.sh.

## Claude Code
- Session tools are the repo claude-tools (`claude-new`, `claude-pick` on Super+a, `claude-fresh`, `claude-tmux`, `claude-statusline`, `claudio`), linked into ~/.local/bin; use in docs/SESSIONS.md. Sessions now run inside one tmux session per folder (`claude-<folder>`); `claude-pick` shows `▶ live`. `pc-admin` is the numbered session for fixing the computer.
- `agy` (Antigravity CLI, Gemini; binary ~/.local/bin/agy, not apt) 1.5.29, the latest on 2026-12-11; the shell function `agy` picks a model, `command agy` skips it. `zk-upgrade` (apt + `agy update` + Neovim tarball + WezTerm nightly and Sunshine `.deb`; `--check` compares only) is the one command for upgrades; ONLYOFFICE `.deb` is not in it yet. Neovim is 0.13.0.
- ~/CLAUDE.md imports this file through the symlink ~/.claude/STATE.local.md. Memory: ~/.claude/projects/-home-zeke/memory/.
- Context cost: a fresh `home` session already starts at about 49k tokens (about 25% of 200k); this file is part of it, so keep it short.

## In progress
Making Claude Code sessions easy to launch and share between this desktop, the Arch desktop and the phone. Steps 1 to 7 and the tmux step 1 (sessions in tmux, `▶ live`, the status line) are done; step 2 is done too (handoff over a live session asks, ends it, archives the old one for 30 days); not tried on screen yet. Plan and open ideas (8a to 8f): [ROADMAP.md](ROADMAP.md).

## Pending
The full list is in [PENDING.md](PENDING.md); read it before proposing new work. The ones that matter most:
- ssh passwords are still on and /etc/sudoers.d/zeke-nopasswd is still there (also a stray one on the Arch desktop).
- The backup on hs-gateway (~/migration-2026-10-16, holds private keys) is still to delete.
- CI VM trust: user `ci` is root inside the VM and its network reaches the LAN; fine for my own repos only.
- Hyprland (user `zeke-hypr`): not tried on screen yet. Firmware: BIOS 1.54 and Secure Boot updates.

## Known issues
- CopyQ's tray icon can be missing after login: `copyq exit; copyq --start-server &`.
- picom died once without a trace: check `pgrep -x picom`, start it with `picom &`.
- A web app window opened before `xmonad --restart` can stay unmanaged: close it and reopen it from rofi.
- The dropdown terminal does not hide when it loses focus (only on its shortcuts).
- The router's DNS fails for some hosts (such as download.brother.com): resolve through another DNS.
