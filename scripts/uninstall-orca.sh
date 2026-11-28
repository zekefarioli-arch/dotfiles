#!/usr/bin/env bash
# Remove Orca (github.com/stablyai/orca), installed on 2026-11-26 from its .deb.
# Dry run by default: it only prints what it would do. Run it again with:
#   --yes   remove the packages (orca-ide and at-spi2-core)
#   --data  also delete Orca's own user data (settings, cache); never touches your repos
# Usage: scripts/uninstall-orca.sh [--yes] [--data]
set -euo pipefail

DO=0 DATA=0
for arg in "$@"; do
  case "$arg" in
    --yes) DO=1 ;;
    --data) DATA=1 ;;
    *) echo "unknown option: $arg" >&2; exit 2 ;;
  esac
done

# Why only these two: orca-ide's own dependencies (xdotool, xclip, xvfb, python3-gi) were on the
# system before (manual installs), so they stay. at-spi2-core came in with Orca and nothing else
# of mine uses it. No `apt autoremove`: it would also take other leftovers I did not ask about.
PKGS=(orca-ide at-spi2-core)

echo "==> packages: ${PKGS[*]}"
installed=()
for p in "${PKGS[@]}"; do dpkg -s "$p" >/dev/null 2>&1 && installed+=("$p"); done
if [ "${#installed[@]}" -gt 0 ]; then
  # Simulate first: if apt would remove anything else, stop and let me look.
  extra=$(apt-get remove --purge -s "${installed[@]}" | awk '/^Remv/ {print $2}' | grep -vxF -f <(printf '%s\n' "${PKGS[@]}") || true)
  if [ -n "$extra" ]; then
    echo "apt would also remove other packages, not going on:" >&2
    echo "$extra" >&2
    exit 1
  fi
  if [ "$DO" -eq 1 ]; then
    sudo apt-get remove --purge -y "${installed[@]}"
  else
    echo "would run: sudo apt-get remove --purge ${installed[*]}"
  fi
else
  echo "already removed"
fi

# None of these existed before the install (checked on 2026-11-26). Exact names on purpose:
# GNOME's own Orca screen reader uses a lowercase ~/.local/share/orca, which is not this.
echo "==> Orca's user data"
found=0
for d in "$HOME/.config/Orca" "$HOME/.config/orca-ide" "$HOME/.cache/Orca" "$HOME/.cache/orca-ide" \
         "$HOME/.local/share/Orca" "$HOME/.local/share/orca-ide" "$HOME/.orca"; do
  [ -e "$d" ] || continue
  found=1
  if [ "$DO" -eq 1 ] && [ "$DATA" -eq 1 ]; then
    rm -rf -- "$d" && echo "deleted $d"
  else
    echo "found $d  ($(du -sh "$d" | cut -f1))"
  fi
done
[ "$found" -eq 1 ] || echo "none found"
[ "$DATA" -eq 1 ] || echo "(add --data with --yes to delete them)"

echo "==> by hand"
echo "Orca makes git worktrees inside the repos it was used on. In each of them:"
echo "  git worktree list     # then: git worktree remove <path>   and   git worktree prune"
echo "Other places to look if it was set up: a user systemd unit or autostart entry named orca*."
