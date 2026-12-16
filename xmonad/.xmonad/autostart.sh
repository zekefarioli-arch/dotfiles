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
# pasystray is not started: the bar already shows the volume (2026-12-16)
nm-applet &
blueman-applet &
copyq --start-server &
kdeconnectd &        # phone integration (KDE Connect daemon only)
# Pink target when the keyboard's mouse keys move the pointer; needs `xinput` (apt) and the NEO ERGO keyboard.
pkill -f '^python3 .*/kbd-mouse-watch'; command -v xinput >/dev/null && kbd-mouse-watch &
dunst &
# Sunshine (game stream host) on machines that have it. Its unit is WantedBy graphical-session.target,
# which xmonad under LightDM never reaches, so it is started here instead of enabled.
systemctl --user cat app-dev.lizardbyte.app.Sunshine.service >/dev/null 2>&1 &&
  systemctl --user start app-dev.lizardbyte.app.Sunshine.service
