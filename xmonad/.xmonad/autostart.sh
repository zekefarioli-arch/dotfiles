#!/usr/bin/env bash
# XMonad autostart (Fedora laptop and Arch desktop). The bars are started by xmonad, not by this script.

# 1) Display and environment
[ -f ~/.xprofile ] && source ~/.xprofile
autorandr --change --default horizontal

# 2) Compositor (transparency and shadows)
pkill -x picom
# A machine can opt out by creating ~/.config/picom/disabled (the Arch desktop did: its old
# NVIDIA driver had trouble with picom and screen copies). Not tracked in the repo.
[ -e ~/.config/picom/disabled ] || picom &   # config: ~/.config/picom/picom.conf

# 3) Power management and screen saver
xset s off
xset +dpms
xset dpms 300 300 300

# No automatic lock. xss-lock used to run lock-screen on suspend and on lid close, which
# meant a password prompt every time the lid was opened (removed on 2026-10-07 because it
# was a nuisance; see docs/DECISIONS.md). Super+L still locks by hand. To bring it back,
# uncomment the xss-lock line (and run it once in the current session).
pkill -x xss-lock 2>/dev/null || true
# xss-lock -- ~/.local/bin/lock-screen &

xsetroot -cursor_name left_ptr

# 4) Wallpaper
# zk-wallpaper paints the saved image of each monitor (Super+u changes them); without a saved
# choice it uses dark-forest and dark-waves from orangci/walls-catppuccin-mocha
if [ -x ~/.local/bin/zk-wallpaper ]; then
  ~/.local/bin/zk-wallpaper apply &
else
  xsetroot -solid '#1e1e2e'
fi

# 5) System tray applets
# pasystray is back (2026-12-19): the volume icon in the tray, next to the bar's own volume
# (it was dropped on 2026-12-16 and I asked for it again; see docs/DECISIONS.md)
nm-applet &
pasystray &
blueman-applet &
copyq --start-server &
kdeconnectd &        # phone integration (KDE Connect daemon)
kdeconnect-indicator &   # its tray status icon (battery, connected phone)
# Pink target when the keyboard's mouse keys move the pointer; needs `xinput` (apt) and the NEO ERGO keyboard.
pkill -f '^python3 .*/kbd-mouse-watch'; command -v xinput >/dev/null && kbd-mouse-watch &
dunst &
# Sunshine (game stream host) is not started at login any more (2026-12-19). To stream, start it by
# hand: `systemctl --user start app-dev.lizardbyte.app.Sunshine.service` (stop it the same way).
