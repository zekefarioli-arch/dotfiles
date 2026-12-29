# Decisions

Choices between alternatives, with the reason, so they are not argued again
or undone by accident. Newest first. Each entry: what was decided, what else
was considered, why. Small choices inside a file are explained in a comment
next to the code instead; this file is for choices that shape the system.
If a decision is reversed, add a new entry and mark the old one "Replaced".

## 2026-12-25 · Clickable paths: enable tmux hyperlinks first, an Alacritty `hints` rule only if that fails
Decided: add the `hyperlinks` terminal feature for `xterm*` and `alacritty*` in tmux/.tmux.conf. Claude Code already
emits OSC 8 links for file paths (issue 13008, closed); tmux 3.6 drops them unless the feature is on. Considered:
an Alacritty `[[hints.enabled]]` rule with a script calling `xdg-open` (works with any tool, but needs a regex
and a helper to expand `~` and strip `:line`; kept as the fallback), `FORCE_HYPERLINK=1` in `claude-new`
(only if auto-detection still fails inside tmux). Update, same day: the plain OSC 8 test showed nothing in Alacritty, so the `hints` rule was added too (the default URL hint is copied into the config because own hints replace the default list). Why: it is one line and uses the real links instead of guessing paths.

## 2026-11-28 · Showing a monitor change: a frame flash plus the pointer, not a dim or a bar flash
Decided: after an action that changes the focused monitor, xmonad moves the pointer into the focused window
(`warpPointer` to the centre of the focused window, always; `XMonad.Actions.UpdatePointer` was tried first and
nothing moved on screen) and runs `monitor-flash`, a click-through GTK window that draws a
pink frame around that monitor for about 0.3 s. Considered: flashing Polybar's border (too thin to notice);
`inactive-dim` on the unfocused monitor (permanent, changes the colour of what is read there); moving the
pointer with xdotool (breaks the no simulated input rule; `updatePointer` is xmonad itself). Why the pointer
too: with focus-follows-mouse the pointer decides which monitor is focused, so it was the cause of "the
workspace opened on the other monitor"; `focusFollowsMouse = False` stays an option. Also: picom animates all
geometry changes (0.2 s) because it cannot tell a monitor change from a tiling reflow.

## 2026-10-29 · A short STATE.md, and a `pc-admin` folder instead of working from ~
Decided: STATE.md keeps only what is true now (machine, desktop, apps, known issues) plus pointers;
the plan (ROADMAP.md) and the long to-do list (PENDING.md) are read on demand. Sessions for fixing the
computer start with `pc-admin`, in ~/Zeke_projects/pc-admin, with dotfiles and home-infra added with
`--add-dir`. Considered: moving dotfiles out of ~ (rejected: it means redoing the Stow links and every
path written in scripts and docs, for no gain); opening dotfiles directly (no infra, and mixes with
dotfiles work); only using /clear and subagents (does not cut what loads at the start). Why: ~/CLAUDE.md
and the state file load in every session, and any folder under ~ also loads ~/CLAUDE.md, so only a
smaller STATE saves context; the folder only organises the work. `--add-dir` folders do not load their
CLAUDE.md, so pc-admin's CLAUDE.md tells Claude to read DECISIONS.md and the runbooks itself.

## 2026-10-26 · `agy` asks for the model at the start of a conversation
Decided: `bash/.bashrc.d/agy.sh` defines an `agy` function that, when a person starts a conversation in a
terminal, shows the models of `agy models` (cached a day) and asks; Enter takes Gemini 3.8 Flash Medium.
The choice goes to `--model`, which fixes it for that whole session. No question with `--model`, `AGY_MODEL`,
`-p/--print` or without a terminal, and subcommands are passed through. Considered: a fixed default only
(first version; hides the choice, and Argon is better kept for important work); editing agy's settings.json
(it has no model key; a `~/.agyrc` or `AGY_MODEL` variable suggested by a generic answer do not exist in agy);
`/model` (changes one prompt and restores Gemini 4 Argon); an alias (would hand `--model` to `agy models` and
`agy update`); a wrapper script named `agy` earlier in PATH (it would also change what the `gemini` skill and
Tollbooth's quota timer call, and shadows the real binary). Why: Gemini 4 Argon has its own weekly quota, empty
until 2026-11-01, while Flash and Pro had 85%, and it was spent without anyone choosing it. Not covered on
purpose: scripts and the `gemini` skill call the real binary, so they need `--model` in their own command
while Argon is empty.

## 2026-10-06 · Private and per-machine values stay out of the repo
Decided: printer addresses live in ~/.config/printers.env (not in the repo);
each machine has its own state file, linked as ~/.claude/STATE.local.md,
which ~/CLAUDE.md imports. Considered: keeping the addresses as defaults in
the script (still public); one STATE.md for both computers (describes the
wrong hardware on one of them); a `.env` committed encrypted (more tooling
than the problem needs). Why: the repo is public and the two computers
differ. The old addresses stay in git history; they are private LAN
addresses, so the history was not rewritten.

## 2026-10-06 · Session names per folder, numbered from the saved sessions
Decided: `claude-new` names a session <machine>_<folder>_NNN (folder is
`home` in ~) and takes the next number from the sessions Claude already saved for that
folder; if one exists it shows the last and asks to continue or start a new
one. Considered: a global counter file (the first version), which ignores
what the folder is and cannot be shared between computers without Git
conflicts. The machine part is the first 4 characters of /etc/machine-id
(unique per install, where hostnames may repeat), or the text of
~/.config/claude-new/machine for a readable name such as "arch".
Why: most work happens in a code project, and the folder is what tells
sessions apart. Sessions are stored per machine and never shared; what travels is dotfiles, the docs and the projects on GitHub.

## 2026-10-06 · Fresh Claude Code sessions with a state file
Decided: start a new numbered session (`claude-new`) every so often, with
~/CLAUDE.md, docs/STATE.md and Claude's memory carrying the context.
Considered: one long session. Why: long sessions get slow and less precise;
a fresh one with a short, true state file answers better.

## 2026-10-05 · Scanner through sane-airscan, not Brother's brscan4
Decided: scan over WSD with sane-airscan, scanner pinned by address.
Considered: Brother's brscan4 driver. Why: brscan4 is an unsigned RPM that
Fedora refuses by default; airscan works without it. The auto-discovered
entry failed to open at times, so the address is pinned and that entry
blacklisted.

## 2026-10-05 · Printers: Brother direct, Canon through the server
Decided: print to the Brother at its own address (driverless IPP), and to
the Canon through the CUPS server it is plugged into; cups-browsed off.
Considered: both through the server's shared queues. Why: the Brother is on
the network by itself, so going direct is faster and does not depend on the
server; the Canon needs the server's driver. cups-browsed would add
duplicate queues.

## 2026-10-05 · Google Calendar app as a fullscreen Brave profile
Decided: a separate Brave profile (own window class, extensions, login and
theme) opened fullscreen. Considered: `brave --app`, Flathub web app tools
(Web App Hub, Web Apps, Quick Web Apps). Why: app windows have no side
panel, and the Claude extension needs one plus normal windows for its tab
groups; the Flathub tools create app windows or use WebKit (no Chrome
extensions) and need a large runtime.

## 2026-10-05 · Calendar events from secret iCal addresses
Decided: read events from Google's secret iCal addresses; changes go
through the "Ask Claude…" box (Claude Code with the calendar connector).
Considered: Google Calendar API with OAuth. Why: iCal needs no Google Cloud
project and is read-only, so it cannot break anything; OAuth is deferred.
The addresses work as passwords, so they live only in
~/.config/mini-calendar/ics-url (mode 600).

## 2026-10-05 · Ask Claude through headless Claude Code
Decided: `claude -p` with stream-json, warmed up when the box gets the
focus, retried if the calendar tools are missing; only calendar tools
allowed. Why: claude.ai connectors connect a few seconds after the session
starts; the prompt goes on stdin because --allowedTools would swallow a
positional prompt.

## 2026-10-05 · Own GTK month grid for the mini calendar
Decided: draw the month with plain GTK widgets and CSS. Considered: yad
--calendar, GtkCalendar. Why: yad always keeps a day selected (so other
months highlight a day), and GtkCalendar draws a line under every day once
day details are on. It does not close on focus loss, because focus follows
the mouse.

## 2026-10-05 · No simulated input in the live session
Decided: never drive the X session with xdotool key/type/click; test logic
headlessly and ask me to try the UI. Why: simulated keys switched me to a
text console (Ctrl+F5 became Ctrl+Alt+F5), typed into the browser and went
into i3lock as wrong passwords, after which the session would not unlock.

## 2026-10-05 · Dropdown hides on shortcuts, not from logHook
Decided: hide the dropdown before rofi, Super+Enter and Super+E.
Considered: auto-hide on focus loss from xmonad's logHook. Why: toggling a
scratchpad from logHook put xmonad in a busy loop; nsHideOnFocusLoss has no
effect with this setup.

## 2026-10-04 · Shortcuts in keys.conf over an action catalog
Decided: xmonad.hs defines named actions; keys.conf maps them to keys and is
read at startup. Considered: bindings written in Haskell. Why: changing a
shortcut needs only `xmonad --restart`, a rofi editor and a cheat sheet can
work on plain files, and bad lines produce a notification instead of a
broken build.

## 2026-10-04 · Replay shortcuts by keycode
Decided: the cheat sheet replays shortcuts with keycodes. Considered:
`xdotool key` with key names. Why: by name, xdotool added Alt to F-keys and
switched to a text console.

## 2026-10-04 · Alacritty for the terminal and the dropdown
Decided: alacritty with tmux. Considered: terminator, wezterm. Why: lighter
and faster, and Shift+Enter / Ctrl+Enter reach tmux and Claude Code.

## 2026-10-03 · GNU Stow with --no-folding
Decided: every config is a Stow package installed with --no-folding.
Why: links only files, so programs can still write their own files next to
mine without them landing in the repository.

## 2026-10-03 · Bars relaunched from scratch on monitor changes
Decided: kill all bars and start one per connected monitor each time.
Why: no state to get wrong; no bar is left behind for a monitor that is gone.

## 2026-10-06: web apps with a small script, no keyring
- Decided: `webapp` script, `brave --app=URL` in one shared profile with
  `--password-store=basic`.
- Why: I do not want the keyring password prompt, and I want nothing new
  installed. Basic store keeps cookies in the profile instead of the keyring.
- Considered: webapp-manager (GUI, pulls GTK/Python deps), Nativefier/Electron
  (a Chromium per app, ~200 MB each), unlocking the keyring at login (needs
  PAM setup, the behaviour I want to avoid). Google Calendar stays a separate
  profile because it needs the Claude extension (see its script header).

## 2026-10-06: hiding Brave's toolbar in panel web apps
- Decided: a layout modifier (WebAppCrop) that extends the rectangle of a
  WebPanel-* window upwards by ~86 px and stacks these windows below the
  others: the tab strip and toolbar fall off the screen at the top edge, or
  under the window above anywhere else. The window stays tiled.
- Why: the Claude side panel needs a normal window, which always shows Brave's
  toolbar; it has to be hidden from outside.
- Considered: --app (no side panel); Brave fullscreen (hides the UI but covers
  the bar and other windows, and a hook to sink it again fought two EWMH
  handlers: tried and replaced, commit b70672e); floating window offset
  upwards (leaves the layout); a Chromium patch (too heavy).
- Google Calendar follows the same rule (class WebPanel-calendar, no
  fullscreen) since its fullscreen did not fit xmonad's Full layout.
- Limits: height is a constant to tune. A first version only cropped windows at
  the top edge, and a web app in the second row showed its toolbar again.

## 2026-10-07: no session restore in web app profiles
- Decided: before each launch, if the profile is not running, `webapp fresh`
  sets session.restore_on_startup = 5 (new tab page) and exit_type = Normal in
  the profile's Preferences. Used by webapp and google-calendar.
- Why: Brave restored the previous tab and the launcher added its URL as a
  second one; WhatsApp and Messages allow one session per profile and asked
  "use here". Seen in the session files (tab 0 restored, tab 1 from the URL).
- Considered: dropping the URL when restoring (the first start has nothing to
  restore); a managed policy (RestoreOnStartup) in /etc, which is system-wide
  and would also hit the normal browser. Closing the extra tabs by hand does
  not last.
- Limit: Brave rewrites its preferences on exit, so it only works while the
  profile is not running.

## 2026-10-07: flat GTK menus through ~/.config/gtk-3.0/gtk.css
- Decided: override the theme's popup rules in gtk/.config/gtk-3.0/gtk.css
  (no radius, no margin, no drawn shadow, 1px border).
- Why: Catppuccin-Pink-Dark draws menus as a 12px rounded box inside a
  transparent 20px margin with a shadow, which looked like a square box with
  shadows around it (Mousepad's menu bar).
- Considered: editing the theme itself (lost on updates, outside the repo);
  picom rules (the shadow is drawn by GTK, not by picom).
- Not verified on screen: popup menus cannot be opened without simulating
  input; check it by opening Mousepad's File menu.

## 2026-10-07: Claude launcher in rofi, with context usage
- Decided: `claude-pick` (Python, stdlib only) opens rofi lists for folder and
  session, shows the context of each session (last reply's prompt tokens over
  the window) and suggests a new session with a handoff from 50%. `claude-new`
  stays the one place that names and numbers sessions.
- Why: choosing by hand where to run Claude and when to cut a long session was
  guesswork. The context size is in every reply Claude saves, so it costs
  nothing extra to show it.
- Considered: fzf in the terminal (one more package, and the folder tree and
  colours are nicer in rofi, which I already use everywhere); extending
  `claude-new` itself (one tool, one job); file size or number of messages as
  the metric (they say little: a 28 MB session can still be compacted).
- Limits: the window size is an assumption (200000, or 1000000 if a session is
  above it); the percentage drops by itself after a /compact.

## 2026-10-07: update the project when opening it on the other computer
- Decided: `claude-fresh` (shared code in lib/claude-tools/gitfresh.py) runs
  before every session: 4 s `git fetch`, then `git pull --ff-only` only if the
  tree is behind and clean. Dirty, diverged or ahead: warn and wait for Enter,
  touch nothing. Never merge, force or push by itself. In ~ it works on
  ~/dotfiles. claude-pick shows ↑ ✎ ↓ per folder from what git already knows.
- Why: the two computers share the projects through GitHub, so opening one
  that the other pushed to would have Claude working on old code.
- Considered: asking in rofi before updating (one more click every time); only
  marking the folder (the update stays manual and gets forgotten); auto-stash
  or rebase (can hide or rewrite my work); syncing the folder with Syncthing
  (conflicts, and git already is the source of truth).
- Limits: it needs the network for the fetch (skipped without it); the ↓ badge
  is as of the last fetch, so it is only exact right after opening a project.

## 2026-10-07: the Claude tools and webapp live in their own repos
- Decided: `claude-tools` (claude-new, claude-pick, claude-fresh) and `webapps`
  (webapp) are separate public repos in ~/Zeke_projects, installed by an
  install.sh that links the commands into ~/.local/bin. The dotfiles keep the
  Super+a action, my list of apps (webapps/.config/webapps/apps.conf), the extra
  repos for claude-fresh and the xmonad crop rule. In webapp the apps are a
  list file and the launchers are generated (`webapp sync`) instead of being
  stow-managed .desktop files.
- Why: the dotfiles mix things that only make sense on the Fedora laptop
  (scripts/, system/, STATE.md, laptop scripts in bin/) and the other computer is
  an Arch desktop, so cloning them there would bring all of it. The tools have
  nothing personal and are worth documenting once, for any machine.
- Considered: a new stow package in the same repo (smallest change, but the
  Arch machine still clones the whole mix); reorganising the whole dotfiles by
  machine (too big, touches everything that works); a private repo (the tools
  hold no secrets, and my personal data stays in the dotfiles and ~/.config).
  For webapp, keeping launchers as stow files would tie it to ~/dotfiles.
- Limits: a change to a tool is now two commits in two repos when it also
  touches the dotfiles; claude-fresh in ~ updates them all, so the other
  computer follows on its next session.

## 2026-10-07: session names with the path and the machine as a label
- Decided: `<path>_NNN@<machine>`. The path is the folder from ~ with dashes; the
  machine goes after the `@` and is ignored when looking for the last session
  (the most recent one wins) and for the next number (highest plus one).
- Why: the last folder name alone mixes `~/work/app` and `~/Zeke_projects/app`,
  and a name that carries the machine in front made the sessions of the other
  computer invisible. With the machine as a label, a folder shows the work of both
  computers and the numbers do not collide if their sessions are ever together.
- Considered: the path without the machine (two computers can both create `_001`
  and clash); keeping `<machine>_<folder>_NNN` (does not help to share); dropping
  `Zeke_projects-` from the path of my projects (shorter, but I asked for the path
  from ~ and it keeps one rule for every folder).
- Limits: two different paths can give the same name (`a/b` and `a-b`); the
  sessions themselves are still not shared between the computers (next step).

## 2026-10-07: no automatic screen lock
- Decided: remove `xss-lock` from the session. The screen is locked only by hand, with
  Super+L (`lock-screen`, i3lock).
- Why: xss-lock ran `lock-screen` on every suspend and lid close, so each time I opened
  the lid I met a password prompt. The logs showed the lock came from the lid and the
  suspend, not from inactivity (the X screen saver was already off).
- Considered: keeping the lock only on suspend but not on the lid (a closed lid suspends
  the laptop anyway, so it changes nothing); a longer delay (there is no delay, it locks
  before sleeping); locking only on battery. The cost is that anyone who opens the lid
  of a suspended laptop finds the session open, which matters most away from home.
- To restore it: uncomment the `xss-lock` line in xmonad/.xmonad/autostart.sh and start
  it once. The `lock-screen` script stays.

## 2026-10-07: a git hub on the home media server, each machine pushes to two places
- Decided: bare repositories on the media server, owned by a restricted `git` user whose shell
  is `git-shell`, reached over ssh. Every clone has `origin` on the hub with two push URLs, the
  hub and the public copy (GitHub, or GitLab for the private repo), and a spare remote for
  away from home. The tests keep running on the laptop and the Arch desktop.
- Why: one central copy at home that every computer reaches quickly and without the internet
  (claude-fresh fetches from it), and a second, off-site copy at no cost; GitHub also failed
  to create private repositories on the day I did this. A repository that had no remote at
  all (a private one on the Arch desktop) got its first copy.
- Considered: the router as the server (more disk, but it is the machine exposed to the
  internet and the one that must not break); reusing my own user (it is in the `docker` group,
  which equals administrator, so every added key would grant that); the server pushing to
  GitHub and GitLab by itself with a hook (it would need their tokens stored on the server);
  Forgejo or Gitea (a web page and more to maintain; it can be added later on top of the same
  repositories); moving every repo at once instead of five.
- Limits: the hub has no backup of its own; away from home it needs the VPN, and the spare
  remote covers that; a push away from home reaches only the public copy and reports an error
  for the hub.

## 2026-10-12: Gemini from Claude Code through the Antigravity CLI, with the Gemini CLI as fallback
- Decided (later the same day): `agy`, the Antigravity CLI, is the default, because it runs on the Google AI
  Pro plan the user already pays for, reads files with its own tools and returns JSON headless
  (`agy --print ... --output-format json --mode plan < /dev/null`); stdin text is not read, so inputs go in
  files. The Gemini CLI below stays as the fallback on the API key.
- Decided first: Google's Gemini CLI (`@google/gemini-cli`, installed by npm with `--prefix ~/.local`,
  no sudo and no system package) authenticated with an AI Studio API key kept in the system
  keyring, and a user skill `gemini` in the `claude` package that tells every Claude Code session
  how to call it headless (`gemini -p ... -o json --approval-mode plan`, files by `@path`).
  Claude calls it from Bash like any other tool, in any project.
- Why: a second model that did not write the content catches wrong keys and ambiguities the
  author cannot see (it found 15 items in the young learners mocks on 2026-10-11); the CLI is
  one maintained command, reads files, returns JSON and needs no code of ours. The Google-account
  free tier stopped serving the CLI the same day ("migrate to Antigravity"); the key route was
  verified to work and costs cents at this volume.
- Considered: a community Gemini MCP server (a typed tool for Claude, but third-party code and
  dependencies to trust; can still be added on top of the same key if a tool feels better than a
  command); Composio or another hosted MCP gateway (prompts and code pass through a third party,
  plus an account and a plan); driving Antigravity, which is installed (its internal `agentapi`
  only works inside a running IDE session and keeps the answers in the IDE's own database);
  the Code Assist project and Vertex AI modes of the CLI (both answer "no valid licence" without
  a paid plan); a script of our own against the Gemini API (more to maintain for no gain).

## 2026-10-14: CI pipelines for private repos: cut the minutes first, a runner only on a dedicated machine, never on the router
- Decided: GitHub stays the home of the code and the pull requests. When the free Actions minutes
  (2,000 a month on the Free plan) run out, the first step is to spend fewer: end-to-end tests only
  on `main`, no CI for docs-only changes, fewer Dependabot pull requests. If that is not enough, run
  the same workflows on a self-hosted GitHub Actions runner (`runs-on: self-hosted`) in a container on
  a dedicated machine: ephemeral (one container per job), with CPU and memory limits and no route to
  the rest of the LAN. Deploy jobs stay on GitHub's own runners, so the server keys never reach the
  house. The spare laptop (inspiron) is the first candidate; a second 16 GB module would help.
- Never on the router (hs-gateway): it does PPPoE, NAT, DHCP, DNS and the VPN for the whole house, so
  a full Gradle and Playwright run would starve the network, Docker rewrites firewall rules there, and
  a PR's code would run on the machine that every packet crosses. It already runs a few containers;
  that is not a reason to add heavier ones. This reverses the line "CI, long builds" that the
  machines inventory listed for it; it agrees with the 2026-10-07 decision, which kept the git hub
  off the router because it "must not break".
- Considered: moving the repo to GitLab (400 free minutes, rewrite the pipelines, Dependabot has no
  equivalent there, pull requests do not migrate); a GitHub Enterprise trial (the repo would have to move
  into an organisation, and it asks for a card); making the repo public (free minutes, but private
  notes and content live in it); a separate CI server such as Woodpecker or Jenkins (own pipelines to
  rewrite and another service to maintain); paying for Pro ($4, only 1,000 more minutes).
- Open: whether GitHub lets a self-hosted runner start while the Actions billing notice is on (should
  be, since it uses no minutes; to be tested). Nothing is installed yet.

## 2026-10-14 (later): the CI runner goes on the new Ryzen desktop, in a Debian virtual machine
- Decided: when the new desktop arrives (Ryzen 9 9900X, 12 cores and 24 threads, 16 GB DDR5 now and 32 GB later,
  1 TB, two Ethernet ports) it is both my workstation and a 24/7 machine. The host runs Fedora for work.
  The GitHub Actions runner lives in a Debian 13 virtual machine (KVM) on it: about 6 threads and 8 GB, lower
  CPU priority than the host so work stays smooth, one runner and one job at a time, deploy jobs still on
  GitHub's runners. The suspend setting must be off while it serves CI. Until it arrives the first step stays
  the same: spend fewer GitHub minutes.
- Why: a Debian guest gives the CI the environment it was written for (`apt`, Playwright `--with-deps`, Docker
  without SELinux or firewalld surprises), and the code of pull requests and dependencies runs apart from my
  files and sessions; if anything goes wrong the VM is deleted and rebuilt. Fedora on the host keeps
  newer packages for development, which Debian stable would not.
- Considered: the runner directly on the Fedora host (needs three workarounds: Playwright `--with-deps`, SELinux
  `:z` on mounts, firewalld with Docker, and runs untrusted code beside my files); Debian on the whole machine
  (old packages for daily work); the router, the media server (i5-4570T, 4 threads, a 3.9 GB /var, 9 media
  services) and the spare laptop (see the entries above; they stay rejected).
- Supersedes the "first candidate: the spare laptop" line of the entry above; that one stays as history.

## 2026-10-16: the laptop moves from Fedora 44 to Ubuntu Server 26.04 LTS
Decided: replace Fedora on the ThinkPad with Ubuntu Server 26.04.1 LTS (minimized, text
installer) and build the same desktop on it from these dotfiles. The plan, the package map
and the checklists are in docs/UBUNTU-MIGRATION.md. The old 236 GB disk stays untouched as the
way back, and a backup of everything changed since it was copied is on the gateway.
Considered: staying on Fedora (a release is supported for about 13 months, so it means an
upgrade or reinstall every year); Ubuntu Desktop (brings GNOME and snaps, against the light
system I want); cloning the Fedora disk onto the new install (different distribution, so it
cannot work); an in-place conversion (not possible). Why: I asked for the latest stable LTS, which has
five years of security updates, on a base that is as small as the Fedora one. Filesystem: ext4 (chosen
on 2026-10-16: the installer makes it without manual steps, and the dotfiles plus the backups cover what
snapshots did). Still open: whether picom 12.5, the Ubuntu version, accepts
every line of the picom.conf (the rules syntax is from picom 12, so it probably does).

## 2026-10-16 (later): the router may hold files I ask it to hold, nothing more
Decided: `hs-gateway` stays read-only for Claude by default, but Claude may write files in
zeke's home directory there when I ask for that task (the first use: the backup of the laptop for
the move to Ubuntu, in ~/migration-2026-10-16). Everything else of the 2026-10-14 rule stands: no
services, CI runners, build jobs or containers, and no changes to its firewall or Docker setup.
Considered: keeping it strictly read-only (the backup would have needed another machine, and the
only one with free space and no role in the network is the router's own /home partition, 596 GB
free, separate from the system disk); allowing any change on it (the reasons of 2026-10-14 still
hold: a heavy job would starve the network of the whole house, and Docker rewrites firewall rules
there). Why: the risk the rule guards against is load and broken routing, and a static file in
a user's home adds neither.

## 2026-10-17: the laptop moves to Ubuntu 26.04; NetworkManager is switched with a reboot, not `netplan apply`
- Decided: Ubuntu Server 26.04 (minimized) plus the dotfiles desktop, built by scripts/ubuntu-post-install.sh and the
  backup on the gateway, driven over ssh from the Arch desktop (the plan said the gateway, but the router should run
  nothing, so it only served the backup). Kept from the earlier plan: ext4, no snaps, ufw, NetworkManager.
- NetworkManager takes over the network only by a reboot. Two attempts with `netplan apply` while systemd-networkd
  and NM both ran left two wpa_supplicants fighting for the card and the laptop off the network. What worked: write the
  NM netplan file, disable systemd-networkd, enable NetworkManager, reboot, with a boot-time fallback unit that
  restores the old netplan if there is no default route after 4 minutes.
- Restoring Brave profiles copies Chromium's `SingletonLock` (it names the old host); delete the `Singleton*` links or
  the browser waits forever (it blocked `findajob`).
- Cloning the old Wi-Fi MAC to get the reserved address `.20` back did not work, so the laptop keeps a new address.
  To get a fixed one, change the router reservation to the new MAC (c0:3c:59:ed:84:f1).

## 2026-10-17: `machine`, a tool for the name and the fixed address; reservation in the router, not a static address
- Decided: a small tool (bin/.local/bin/machine) because the disk moves between computers. The address is a DHCP
  reservation in the router (dnsmasq, runbook dhcp-reservation in home-infra); the tool picks a free number, refuses
  the taken ones and prints the command, and never writes to the router (hs-gateway stays read-only for Claude).
- Considered: a static address in NetworkManager on the machine (works without the router, but can clash with the
  pool or another machine and spreads address management over every computer). Rejected.
- The taken numbers and the pool live in the private repo home-infra (config/machine-network.conf), linked as
  ~/.config/machine/network.conf, because dotfiles is public and the home addresses are private; the tool refuses to pick
  a number if the list is missing. The pool range is refused too, so a reserved number is never handed out.
- A reservation is by MAC: when the disk goes to another computer the network card changes, so the tool has to be run
  again there. Numbers .20 and .21 stay refused: they are still reserved in the router for the old MACs.

## 2026-10-17: CopyQ without a tray icon in Polybar
- Decided: leave it. CopyQ 13 is built on Qt6, which only speaks StatusNotifier, while Polybar's tray is XEmbed only; Ubuntu has no
  `snixembed` package. It works the same through `Super+V` (`copyq toggle`).
- Considered: building snixembed from source (needs valac and GTK dev packages just to compile; against keeping the system light).

## 2026-10-17 (later): the CopyQ tray icon did work; the earlier entry is wrong
- Reversed the entry above: CopyQ docks in Polybar's XEmbed tray (it showed as a 21x21 client) once it is restarted, so
  there is no need for snixembed and the Qt6/SNI explanation was a wrong guess, made without testing a restart first.
  The icon was most likely lost because Polybar was relaunched by hand after CopyQ had started.
- If the icon is missing after a login, the cause is the start order (CopyQ before the bar's tray). A fix would be to
  start CopyQ after the bars in autostart.sh; not done yet, to see whether it happens.

## 2026-10-17: try Hyprland in a separate admin user, xmonad stays as it is
- Decided: Hyprland is installed system-wide (apt, 30 small packages, no recommends) but its configuration lives only in the
  user `zeke-hypr` (administrator, in groups sudo and video), in a stow package `hypr` on the branch `hyprland` of that user's
  clone of dotfiles. At the login screen I choose the user; `zeke` keeps xmonad, polybar and picom exactly as they are.
- Considered: a nested Hyprland in a window of the xmonad session (xmonad grabs Super, so the shortcuts could not be tried
  as they are); the same user with another session (a half-ported config could break `zeke`'s files). Rejected.
- Theme: Catppuccin Mocha with the pink accent as a palette file (mocha.conf, from the same colours as catppuccin/waybar,
  because catppuccin/hyprland no longer has the file at its old path). Full rices (HyDE, end-4, JaKooLit) not installed:
  they pull dozens of packages and overwrite configs, against keeping the system light; to be looked at only if I ask.
- Layout mapping: Tall = master (left), Mirror Tall = master (top), ThreeColMid = master (center), Full = maximize.
  Grid and my own F1Layout have no equivalent. Hyprland 0.55 deprecates hyprlang for Lua: this config is for 0.53.

## 2026-10-17: the disk moves to the Ryzen 9 desktop; name `zeke-ryzen9-desktop`, address `.23`
- Decided: hostname and `claude-new` label `zeke-ryzen9-desktop` (set with `machine name ... --hostname` plus the 127.0.1.1 line of
  /etc/hosts). Fixed address `.23` as a DHCP reservation by the desktop's wired MAC, next to the other fixed machines (.20-.22).
- Considered: keeping `.140` (it is inside the DHCP pool 50-200, so the router could hand it out; the tool refuses it); `.24` and
  `.30` (also free, no reason to prefer them). Kept the label equal to the hostname so there is one name to remember.
- The reservation was run by hand (the router is read-only for Claude) with the command printed by `machine ip 23`, then
  `machine ip --renew`: the desktop has 192.168.0.23. 23 is now in `reserved=` in home-infra/config/machine-network.conf.
- The old laptop MAC reservations (.20, .21) stay as they are, as decided on 2026-10-17 above.

## 2026-10-17: the ThinkPad gets its own state file, STATE-thinkpad.md
- Decided: STATE.md stays the Ryzen 9 desktop's (the 1 TB Ubuntu disk went there), and the ThinkPad, back on its 256 GB Fedora
  disk and renamed `zeke-thinkpad-x13`, has docs/STATE-thinkpad.md, linked as ~/.claude/STATE.local.md. Same layout as STATE-arch.md:
  what is specific to the machine, and a pointer to STATE.md for the shared desktop.
- Considered: keeping the laptop in STATE.md (sessions here would read another machine's hardware and network); copying the whole
  STATE.md (two long files to keep equal). Rejected. The STATE.md "Pending" still carries a few ThinkPad items from before the
  move; they are repeated in the new file and can be cleaned up there later.

## 2026-10-17: Alacritty font size per machine, in an untracked local.toml
- Decided: alacritty.toml no longer sets `font.size`; it imports ~/.config/alacritty/local.toml (outside the repo), where each machine
  sets its own (ThinkPad 11.0, Ryzen 9 8.5). dropterm.toml imports alacritty.toml, so it inherits the size. A missing local.toml is skipped.
- Why not just override in local.toml while keeping a size in the shared file: Alacritty loads imports first and the importing file last,
  so the shared value would win. The size has to be absent from the shared file.
- Considered: lowering or raising the shared value (it just moves the problem to the other machine); editing the stowed file by hand
  (the next pull overwrites it). Rejected. A machine with no local.toml gets Alacritty's default size (11.25).

## 2026-10-17: the CI runner is a persistent runner in an Ubuntu Server 26.04 VM on the Ryzen 9 desktop
- Context: the free GitHub Actions minutes ran out (2,000 a month) and I could not test any saving, because Actions was blocked. Only the
  private repo `mock-oclock` spends them: its CI ran 167 times in the first 17 days of October, five jobs of about 3 minutes each,
  billed per job rounded up. This puts the 2026-10-14 plan into practice.
- Decided: a KVM virtual machine, `ci-runner` (6 vCPU, 6 GB, 80 GB, low CPU priority, autostart), with a GitHub Actions runner as a
  systemd service. The five CI jobs take `runs-on` from the repository variable `CI_RUNNER` and fall back to `ubuntu-latest`, so the
  runner can be switched off without a code change. `deploy.yml` stays on GitHub. GitHub did start the runner while the Actions billing
  notice was on, which was the open question of 2026-10-14; the five jobs passed on it in about 5 to 6 minutes, one at a time.
- Guest OS: Ubuntu Server 26.04 LTS, not the Debian 13 of the 2026-10-14 plan. Debian was built first and worked, but the CI is written for
  `ubuntu-latest` and Debian needed three patches (the `docker compose` plugin, pip's PEP 668 block, Playwright's dependency list);
  Ubuntu needed none, and it is the same release and kernel as the host. Considered: Ubuntu 24.04 (closer to `ubuntu-latest`, but older
  and no reason to prefer it once 26.04 passed the whole CI). The Debian VM was deleted.
- Persistent runner, not ephemeral: an ephemeral runner needs a GitHub token inside the VM to register itself again after each job, and
  that is where the code of pull requests runs. A persistent one only holds its own runner credential, and the VM can be rebuilt. Revisit
  with a controller on the host if it ever matters. Only for private repos: never for forks of public ones.
- Hooks, not workflow changes: the e2e job's `docker compose` leaves root-owned files in the workspace and the next `checkout` failed. A
  runner hook (job started and completed) fixes the ownership and removes leftover containers, networks and volumes, so the repository
  stays the same as on GitHub's runners.
- Seeing it: ttyd (current step) and Glances (CPU, memory, containers) as web panels on demand through an ssh tunnel, not as services.
  Cockpit and Netdata were rejected: always-on services and many more packages. Glances comes from PyPI because the Ubuntu package ships
  without its web files.
- Boot detail worth remembering: the Debian cloud image looped in GRUB with BIOS boot on this CPU (any CPU model); UEFI and q35 fixed it.
- Not on the router, as decided on 2026-10-14 and recorded in ~/CLAUDE.md.

## 2026-10-17 (later): the CI runner's web panels are always on, behind a password, served by the Ryzen
- Decided: the live view of the runner (ttyd) and of the VM's load (Glances) are two systemd services in the VM, listening only on the VM's address in
  libvirt's NAT network, and nginx on the Ryzen proxies them to the home network (the ttyd and Glances default ports) with basic authentication. ufw
  lets only the home network reach those two ports. The VM's address is reserved in libvirt so the proxy keeps working after a reboot.
  This replaces the first design of the same day, an on-demand ssh tunnel to `localhost` on the laptop: it needed a command and a terminal each time,
  and a suspended tunnel (Ctrl+Z) or a cut one left the pages dead.
- Why: I want to open the two pages whenever I like, from any device at home, and see nothing when there is nothing to see. The cost is small: about
  90 MB of RAM and 1 to 2% of a core for Glances in the VM, a few MB for nginx on the Ryzen.
- Considered: keeping the tunnel as a permanent user service on the laptop (works only on that laptop); a bridge so the VM has its own LAN address (puts
  a runner that executes pull requests' code on the LAN, against the isolation of 2026-10-14); `systemd-socket-proxyd` (no password: Glances shows every
  process and ttyd shows job output); Caddy (about 50 MB for the same job); Cockpit and Netdata (always-on, many more packages). nginx-light is four small packages.
- Accepted risk: basic authentication over plain HTTP on the home network, so the password is visible to anyone who can sniff my LAN. It protects a read-only
  monitoring page; the password is not to be reused. The password is set with `ci-panels-passwd` on the Ryzen and never goes through a chat or a command line.
- Fails closed: an empty password file lets nobody in. Not tried over the VPN.

## 2026-10-17 (later still): the CI runner VM serves a second private repo, with a lock between the runners
- Decided: `due-card` (Elixir and Phoenix, one CI job against PostgreSQL) uses the same VM through a second runner, because it also needs the free minutes
  that ran out and a personal account cannot share one runner between repositories. Its `ci.yml` reads the runner from `CI_RUNS_ON`, as in `mock-oclock`.
  That repo works on `main` with no pull requests (its ADR 0002), so the change was first validated with a manual run on a throw-away branch and then the
  same commit went to `main`, which stayed green.
- A **VM-wide lock** in the runners' job hook: one job at a time in the VM, whichever repository it belongs to. Without it the cleanup that runs between jobs
  (remove every container) would kill the containers of a job running for the other repository, and the two would share Docker and ports (`due-card`
  publishes the Postgres port of the host). The hook tells the start from the end of a job by who holds the lock, so one file serves both and could be swapped
  in place while a job was running, with no runner restart.
- Considered: a second VM for `due-card` (about 4 GB less for the desktop, more to maintain); no lock and run both at once (cleanups kill the other's containers,
  and Gradle plus Playwright plus Elixir at once do not fit in 6 GB); waiting until `due-card` burns minutes again (it had none this month). Rejected.
- Cost: jobs of the two repos wait for each other. Dependabot adds up: touching its configuration made four pull requests refresh at once and the queue of about
  25 jobs took half an hour to drain.
- `erlef/setup-beam` needs `ImageOS=ubuntu24` in the runner's environment on a self-hosted machine; it passed the first time on Ubuntu 26.04.

## 2026-10-17: model routing with agents that carry their model, not an MCP and not a rule to remember
- Decided: the full-stack blueprint and frontend-kit route work to the cheapest model that does it through **agents whose file names the model** (`model: haiku`,
  `sonnet` or `opus` in the frontmatter, which is what Claude Code reads): mechanical work on haiku, building and reviews on sonnet, architecture, security, the data
  model, ADRs and design decisions on opus. The skills run on sonnet and delegate by agent name without passing a model (a model passed per call overrides the one in the
  file). The values are in one `models.conf` per kit and `models apply` copies them into the agents, so changing a model is editing one line.
- Why: it is enforced by the agent file, it needs no process to run, and an agent that meets a decision that is not its own is told to stop and say so, so a cheap
  model does not settle an expensive question by guessing. A skill cannot change the main session's model for good (that is `/model`), so the cheap way is a session
  on a cheaper model that delegates up.
- Considered: an MCP server (a process to keep running to expose what a command and a skill already give; against keeping the system light); a rule in CLAUDE.md or
  in the skill asking the model to remember to pick the model (not enforced); one model for everything (pays the top price for typing, or risks the cheap one deciding
  an architecture); `CLAUDE_CODE_SUBAGENT_MODEL` (one value for all agents; it is only the default and is overridden by the agent file); a plugin bundle (possible, but the
  agents are user-level files linked by `install.sh`, like the skills, with nothing to publish).
- Not measured: the mapping is a reasoned default. If a cheap agent keeps failing at some kind of task, move it up a level in `models.conf`.
- Based on the Claude Code documentation fetched on 2026-10-17 (summaries of the sub-agents, skills and plugins pages): the plugin side (that plugin agents may set a model) was
  inferred, not stated; the agents here are user-level files, so it does not matter.

## 2026-10-17: Claude Desktop installed lean (no Cowork, no keyring)
- Decided: install `claude-desktop` from Anthropic's apt repository (key fingerprint checked) with `--no-install-recommends`, plus
  `socat`. That is 2 packages; the default install pulls 55 (QEMU, OVMF, virtiofsd for the Cowork tab, plus gnome-keyring).
- Considered: full install (heavy, and Cowork needs a VM and the `kvm` group; against keeping the system light); adding
  gnome-keyring (10 more packages, and the webapp profiles use `--password-store=basic` so that no keyring ever asks for a
  password). Consequence: the app may not remember the sign-in between launches. If that is annoying, `sudo apt install
  gnome-keyring`; for Cowork, `sudo apt install qemu-system-x86 ovmf virtiofsd` and `sudo usermod -aG kvm $USER` (the CPU has svm).
- The unofficial community builds were not considered: Anthropic ships an official package for Ubuntu.

## 2026-10-17 (later): QEMU/KVM installed after all, for Cowork and the CI virtual machines
- Reversed in part the entry above: QEMU (`qemu-system-x86`, `ovmf`, `virtiofsd`; 24 packages with `--no-install-recommends`) is
  installed, and `zeke` is in the `kvm` group. Reason: Cowork is wanted, and the CI runner already decided on 2026-10-14 needs a VM on
  this desktop anyway, so the virtualization stack is shared. gnome-keyring is still left out.
- Note on 2026-10-14: the host of that VM is now Ubuntu 26.04, not Fedora. Cowork and a CI VM each reserve RAM: the desktop has 14 GiB
  today and 32 GiB is planned.
- Not decided yet: libvirt/virt-manager or plain QEMU scripts for the CI VM (separate step, options first).

## 2026-10-18: the router may run light services; runners and untrusted code still may not
Decided: `hs-gateway` can host light services and containers as long as it has spare CPU and
RAM (first candidate: none yet; the code index of ia_general_workflow_improvement runs on the
desktop because it needs the code on disk). Each one with CPU and memory limits and no host
networking. Still off limits: CI runners, build jobs and anything that runs untrusted code
(they "can break everything" on the machine every packet crosses), and changes to its firewall
or to the existing Docker setup. Files in the home directory on request, as decided on 2026-10-16.
Considered: leaving the 2026-10-14 rule as it was (it kept the router untouched, but the machine
has idle capacity and I accept the risk for small services); allowing anything (rejected: a heavy
job or a PR's code on the router would starve or expose the whole house, the reasons of
2026-10-14). This loosens the "no services or containers" part of the 2026-10-14 and 2026-10-16
entries; the rest stands.

## 2026-10-18: the Ryzen 9 desktop's root volume grows to 300 GB, not to the whole disk
- Decided (this machine only; the ThinkPad and the Arch desktop have their own disks and state files): extend `ubuntu-vg/ubuntu-lv` from 100 GB to 300 GB with `lvextend -r -L +200G` (online,
  ext4). The disk is 931 GB; the installer had allocated 100 GB and left 828 GB unassigned, so `/`
  showed 86% used with 80 GB in use. Largest users: the CI VM disk (34 GB of its 80 GB limit),
  Claude Desktop's VM bundle (12 GB), Podman images and the Rust build directory.
- Considered: extending to the whole disk (nothing is gained today and it removes the free
  space for another volume or LVM snapshots; an ext4 volume is easy to grow and hard to shrink);
  extending by 300 GB (more than the expected need of about 150 to 190 GB: current use, the CI VM
  growing to its limit, the models and indexes of the projects to come); only cleaning up (about
  6 GB, and the CI VM can still grow into what is left).
- Later: grow again the same way if needed; the unassigned space is the reserve.

## 2026-10-18: `ci-status` reads each runner from its systemd service, over ssh
- Decided: one ssh call to the VM (as `ci`, with the existing key, non-interactive) reads, per runner
  service (`actions.runner.<owner>-<repo>.<name>`), the cgroup's `anon` memory (its processes and its
  jobs), `file` (cache the kernel gives back) and peak, and whether a `Runner.Worker` (a job) is running.
  The memory the VM holds on this desktop comes from its qemu process in /proc; `gh` adds the runs waiting.
  Shown as a notification on Super+C, like Super+I.
- Why: the runner is a service, so its cgroup contains exactly its own processes and its jobs; a
  per-process view cannot tell which runner a job belongs to (both run as the same user).
  `file` is shown apart because it was most of what a runner "used" (1.1 GiB of 1.3 GiB when idle).
- Considered: Glances' web API on the VM (works without ssh, but has no parent process, so the
  memory of a job cannot be assigned to its runner); the QEMU guest agent (not configured in the VM);
  the nginx panels (behind a password, built for the eye); the host's view alone (it only sees the whole VM).
- Not done: making the VM give memory back by itself when no runner is busy. Free page reporting is
  on (in the VM definition and in QEMU) and returns only large contiguous blocks, so the VM keeps
  about 5 GiB after a job. A timer that shrinks and restores the balloon while idle was proposed and is waiting for an answer.

## 2026-10-18: Super+Q compiles first, restarts only on success, and shows the error in a terminal window
- Decided: the action `restart-xmonad` runs `xmonad-reload`: `xmonad --recompile`, then `xmonad --restart`
  only if the first succeeded. On failure: no restart (the running xmonad is untouched), the formatted error
  goes to the clipboard, to a floating alacritty window (class `xmonad-error`, centred in xmonad.hs) and to
  a critical notification; on success a notification says "xmonad configuration reloaded".
- Why: with `;` the restart happened even when the compilation failed, and nothing said so. A terminal
  window, not a notification, because its text can be selected and copied (the user asked for that); the
  message is the file and place, GHC's explanation, six lines of the file around it (GHC's own excerpt has one),
  and a hint, because a parse error is usually reported lines after the real mistake. The clipboard gets
  the plain text, the window the coloured one, both whole.
- Found while testing: `xmonad --recompile` opens an `xmessage` window with the error whenever it
  fails and keeps our pipes open, so the script waited forever for someone to click it (and left a window
  on the screen). A stand-in `xmessage` that does nothing goes first in PATH for that call.
- Considered: only a notification (cannot be copied, dunst cuts long text); `xmessage` as xmonad does
  (ugly, no colours, blocks); rofi or zenity (a dependency for a text box); a new shortcut next to the old one
  (two ways to do the same, one of them wrong); testing on the real `~/.xmonad` (a mistake there is exactly
  what the tool is for, so every test uses XMONAD_CONFIG_DIR with a copy).

## 2026-10-18: the CI VM gives its unused memory back with a timer inside the VM
- Decided: `ci-trim-memory` runs inside the VM as a systemd timer (every minute, as root). If no
  `Runner.Worker` process exists (a pgrep that fails for any reason other than "no process" counts as "unknown", not as "no job"), the 1-minute load average is under 0.30 and the cache is 300 MiB or more,
  it runs `sync`, drops the page cache and compacts memory; the VM's free page reporting (already on) then
  returns the freed blocks to the host. Otherwise it does nothing, and says nothing when there is nothing to give back.
- Why: measured inside the VM, after a job it held 2.4 GiB of disk cache and 1.4 GiB of free memory in
  small fragments next to 0.5 GiB of processes. The host keeps every page the guest ever touched until the
  guest says it is free, and free page reporting only says it for blocks of 2 MiB or more (order 9), so the
  host held 5.1 GiB of a VM that used 1.4 GiB. A cache that is dropped and a memory that is compacted become
  such blocks. The cost is that the next job reads its files from disk once more; it cannot lose data.
- Why inside the VM and not from the host (inflating and deflating the balloon with `virsh setmem`): the user
  chose it, it needs no libvirt permission on the host, and the VM knows whether a job runs. A host-side timer
  stays the alternative if the VM ever has no root.
- Why the load average and not only "no job now": between two jobs of a queue no `Runner.Worker` exists for
  a few seconds, and emptying the cache then would slow the next job for nothing; the load of the minute that
  just ended is still high in that gap. First version: the 5-minute average, which fell under 0.30 only about
  9 minutes after a job (it is a slow exponential: 1.7 to 0.3 takes 5 min x ln(1.7/0.3)). The user pointed out
  that waiting 10 minutes with nothing running made no sense; changed to the 1-minute average and a timer
  every minute: about 1.5 to 2 minutes after the last job, and still safe in a queue. The timer is silent
  when it does nothing, since it now runs 1,440 times a day.
- Tested: seven cases against the real script with fake /proc files (tests/test_ci_trim_memory.py; breaking the
  job check makes a test fail); in the VM, one pass took the cache from 3.1 GiB to 0.7 GiB and the free memory
  from 1.8 to 4.3 GiB, and the first automatic pass correctly skipped ("busy lately"). A job started right after
  that pass and used the memory again, so a clean measurement of what the host gets back was made later, when idle.

## 2026-10-18: `ci-status` also triggers the memory give-back, but only with GitHub's queue empty
- Decided: when the shortcut finds no runner working AND GitHub shows no run waiting or running AND the VM
  holds at least 512 MiB more than it uses, it runs `ci-trim-memory.sh --now` in the VM (ssh, sudo), waits
  until the host's reading settles (every 3 s, up to 36 s) and replaces the notification with the result. With
  anything waiting, or when GitHub does not answer, it does nothing and says why. `--no-trim` makes it read-only.
- Why: the user asked for it ("when I check and it is 0, tell it to give the memory back"). "0 working" alone
  is not enough: seen twice in one session, the runner shows idle for tens of seconds between two jobs of a
  queue (it asks GitHub for the next one, runs its hooks, takes the shared lock) while runs wait; emptying the
  cache then would make the next job slower. GitHub's queue is the one source that knows a job is coming, and
  ci-status already reads it. (The VM has no GitHub token on purpose, so the timer inside the VM cannot ask.)
- Both ways stay: the timer inside the VM (every minute, under 0.30 load) and this on demand. The first needs
  nobody; the second answers "now" with certainty about the queue.
- Not done: running `--now` when GitHub cannot be reached. A trim never loses data, but it can slow the job
  that starts next, so without a reason to think the queue is empty it waits.

## 2026-10-18: the CI VM's memory is left as it is; options were studied and one is ready if it is wanted
- Decided: no further change to how the VM holds memory. The on-demand give-back (Super+C) and the idle timer
  stay as they are. The user chose to leave it and wait for the 32 GiB upgrade, which removes the cause.
- Measured, not guessed: with the queue empty, one trim returned 1.3 GiB of the 2.4 GiB the guest freed (5.11 to
  3.79 GiB on the host) and the figure crept back to 4.5 GiB within two minutes as the guest reused the pages.
  The host keeps nearly all the VM's RAM (RSS 5.9 GiB for 5.8 GiB), 3.4 GiB of it in 2 MiB host huge pages, and
  free page reporting only returns free blocks of 2 MiB or more, so cache and fragmented free memory stay.
- A second opinion (Gemini 4 Argon, asked to propose solutions given the numbers) and what checking it showed:
  its diagnosis held; a cgroup slice with MemoryHigh would not cover Docker (containers live in their own
  scopes) and 2.6 GiB is below the 3.4 GiB of real use seen in a build; a new job-completed hook would REPLACE
  /home/ci/hooks/clean.sh, which holds the lock shared by the two repos (extend clean.sh instead); the guest
  THP setting it suggested was already `madvise`.
- Ready if it is wanted later, in this order: (1) lower the VM's memory ceiling to 4.5 GiB with
  `virsh setmem ci-runner 4608M --live --config` (the balloon returns memory whatever the fragmentation, works
  with a full queue, undone with the same command at 6144M; real use peaked near 3.4 GiB plus cache);
  (2) at a time with an empty queue, one restart to add `autodeflate='on'` to the balloon (the guest takes
  memory back instead of killing a process) and `cache='none'` on the qcow2 disk (the host stops caching it twice);
  (3) experiment: `echo 5 > /sys/module/page_reporting/parameters/page_reporting_order` in the VM, undone with 9,
  uncertain because of the host huge pages. Not recommended: MemoryHigh limits, jobs in containers on the
  desktop (untrusted code without isolation), a VM per job, host-driven ballooning, DAMON.

## 2026-10-18: last review of the CI-memory work by Fable, and what it changed
- Method: a fresh Fable agent read the uncommitted work (ci-status, the VM script and its units, the tests and
  the three documents) with no conclusions given, read-only and without access to the VM, GitHub or the
  network. Every finding was checked here before being fixed. Nothing critical; seven findings, all real.
- Fixed:
  - The VM script read a failing `pgrep` (exit 2, 3 or 127) as "no job" and would drop the cache, also with
    `--now`, the only guard a running job has against the request from the desktop. Only exit 1 means "no
    process" now; the rest means "unknown" and does nothing. Test added (it fails with the old check).
  - The GitHub queue count ignored `requested`, the state of a run just triggered whose jobs are not queued
    yet: exactly when a job is about to start. It counts as waiting now. gh output that is not JSON is
    "GitHub did not answer" instead of a traceback with no notification.
  - The "asking the VM..." notification lasted 10 s but the result takes 10 to 40 s, and a second Super+C in
    the gap started a second trim. It lasts 60 s and a lock (`$XDG_RUNTIME_DIR/ci-status.lock`) allows one at a time.
  - A VM that vanished between the trim and the reading was reported as "gave back 4.9 GiB": it says "CI VM is off now".
  - As root the script ignores the CI_TRIM_* test variables, so a changed environment cannot make it write into
    other files. (Moot today, see below, but cheap and right if sudo is ever narrowed.)
  - Documents: "more than 300 MiB" was "300 MiB or more"; the journalctl command needs the sudo rule that exists.
  - Tests of main() (`--no-trim`, the order of the two notifications, a failed trim, a queue, the lock, `--print`),
    of the queue count and of the `pgrep` error. 108 tests in the repository now.
- Found while checking (not by the review): the VM user `ci` has `NOPASSWD:ALL` (cloud-init default) and runs the
  jobs, with access to Docker: a job is root inside the VM. Acceptable for the owner's own repositories, and left
  as it is; the VM sits on libvirt's NAT network, which reaches the home LAN. Before running pull requests from
  other people on it, narrow `ci`'s sudo and give the VM no route to the LAN.


## 2026-10-21: shutdown waits 5 s for inhibitors, not 30
- Problem: from the login screen, shutdown sat 30 s doing nothing. The journal showed `Delay lock is active
  (libvirtd) but inhibitor timeout is reached` exactly 30.0 s after `The system will power off now!` in two boots.
  libvirtd's inhibitor is released when the CI VM stops, but libvirt-guests stops it only after logind gives up
  waiting, so logind always waited the whole `InhibitDelayMaxSec` (30 s from unattended-upgrades' drop-in).
- Decided: a drop-in `zz-inhibit-delay.conf` with `InhibitDelayMaxSec=5` (systemd's default), in `system/etc/systemd/logind.conf.d/`.
- Considered: `ON_SHUTDOWN=suspend` in libvirt-guests (saves the VM to disk, slower, the runner reconnects on boot);
  deleting the unattended-upgrades drop-in (a package update puts it back); stopping the VM before every shutdown
  by hand (easy to forget). The VM still shuts down cleanly through libvirt-guests, only 25 s sooner.
- Cost: an unattended upgrade running at the moment of shutdown has 5 s to finish instead of 30.

## 2026-10-31: Sunshine from the official .deb, started by autostart.sh
- Decided: install Sunshine from the LizardByte `.deb` for Ubuntu 26.04 (3 packages with miniupnpc) and start its user unit from `autostart.sh`.
- Considered: Flatpak (a runtime for one tool, against the light-system rule) and the AppImage (no service unit, no udev rules). Enabling the unit was rejected: it hangs off graphical-session.target, which the xmonad session does not reach. Cost: no apt repo, so updates are manual.


## 2026-11-01: ONLYOFFICE from the official .deb
- Decided: install the `.deb` from the GitHub releases with `--no-install-recommends` (adds only 4 font packages).
- Considered: Flatpak (a runtime for one app, against the light-system rule), the snap, and the project's apt repo (adds a third-party source for one package). Cost: updates are manual.

## 2026-11-03: ProtonVPN as plain WireGuard connections in NetworkManager
- Decided: install only `wireguard-tools` and import Proton's WireGuard `.conf` files with `nmcli`, as `wg-home` already is.
- Considered: the official `proton-vpn-gnome-desktop` app (third-party apt repo and GTK/GNOME dependencies, against the light-system rule) and OpenVPN (slower). Cost: no server list or automatic kill switch; one `.conf` per server.

## 2026-11-03: `protonvpn-conf`, a signed-in Brave profile instead of Proton's API or app
- Decided: an own tool (Node + Playwright on the installed Brave, like findajob) with a dedicated profile where I sign in by hand once. It listens to the server list the account page itself loads (load, city, plan, feature bits) and creates or downloads WireGuard configs through the page.
- Considered: Proton's API called directly (answers 400 without the headers of its official apps; sending them would pass as an app that is not this one); the official CLI (beta, needs Proton's apt repo, shows no load that I could confirm); scraping the tables (breaks with the layout).
- Found: the Download button of an already-created config returns a placeholder PrivateKey, so a usable config can only be captured when it is created. Hence one config per machine named `<hostname>-<server>`, never sharing the account's other configs (two machines on one key knock each other offline). Cost: each new server is one more config in the account.

## 2026-11-03: the automatic timezone ignores the Proton VPN
- Decided: `90-auto-timezone` exits when the interface is `pvpn-*` or a `pvpn-*` WireGuard connection is active.
- Why: it takes the zone from the public IP, and with the VPN up that IP belongs to the server's country; my first tests of `protonvpn-conf` moved the clock to Buenos Aires (-03) and a disconnect did not always move it back.
- Considered: handling the `down` event to reset the zone (races with the route coming back, which is what failed) and turning the script off (loses the travel case). Cost: if I travel with the VPN on, the zone is fixed after it is disconnected, at the next network change. `wg-home` is not skipped on purpose, its exit is my house.

## 2026-11-04: Neovim for the Java challenge, with no AI plugins and no spring-boot.nvim
- Decided: keep LazyVim's Java extra (jdtls) and add only REST (kulala), SQL (dadbod), edgy and dial; install `postgresql-client` (4 small packages) for dadbod; map `.njk` to htmldjango.
- Why no AI plugin (Copilot and the like): the task-manager challenge must be written and explained by me, and the repo must carry no AI marks.
- Considered: `spring-boot.nvim` (Spring-aware completion and endpoint search; needs Neovim 0.12+, which came the same day, see the next entry, so it can be added); VS Code with Copilot disabled (works, but jdtls already runs here); a nunjucks/jinja treesitter parser (not needed, htmldjango gives the same highlighting for `{% %}`).
- Found: a new file in `~/dotfiles/nvim` is not active until `stow --no-folding -t ~ nvim` links it (`plugins/java.lua` was silently ignored for a day; check with `ls ~/.config/nvim/lua/plugins/`).
- Found: `Lazy sync` updates every plugin, so the lock file was restored and only the new plugins were installed (`Lazy restore`); a jdtls killed mid-import leaves a workspace that hangs, deleting `~/.cache/nvim/jdtls/<project>` fixes it.

## 2026-11-05: a separate font for Neovim only, through its own launcher (Inter dropped; now Maple Mono NF)
- Decided: open Neovim from rofi in a separate Alacritty window (`nvim-font`, a `nvim.desktop` override) with its own font; currently Maple Mono NF (the free release v7.9, the NF zip, only the 4 styles Alacritty needs, in ~/.local/share/fonts/MapleMonoNF; not Flatpak, not apt). Other terminals keep JetBrainsMono Nerd Font.
- Why Maple: I wanted a font with character (MonoLisa-like cursive italics) and MonoLisa is paid; Maple Mono is free and open, and the NF build carries the icons Neovim's tree needs.
- Also tried: IBM Plex Mono (apt `fonts-ibm-plex`), kept installed.
- Why: Neovim takes the terminal's font, so the font can only differ per window. I wanted the Plex/Inter look in the editor.
- Tried first: Inter (and IBM Plex Sans was considered). Both are proportional: in Alacritty's fixed grid they leave gaps after i, l and t ("ARCHI TECTURE") and squeeze m and w. I had been warned and tried it anyway; seen on screen, it was dropped the same day.
- Considered: the shared Alacritty config (every terminal would change); Neovide (a GUI install for one editor).
- Cost: Plex Mono has no Nerd Font icons, so those fall back to JetBrainsMono and may look different; if they break, change `FAMILY` in `nvim-font` back to "JetBrainsMono Nerd Font". `fonts-inter` stays installed, unused.
- Found: `stow bin` aborts because of stale `__pycache__` files in ~/.local/lib; `nvim-font` was linked by hand like the other scripts.

## 2026-11-04: Neovim 0.12 from the official tarball, not the PPA, AppImage or Flatpak
- Decided: extract the release tarball into `~/.local/nvim-linux-x86_64` and link `~/.local/bin/nvim` to it. Ubuntu 26.04 only has 0.11.6 and `refactoring.nvim` (and `spring-boot.nvim`) need 0.12.
- Considered: the neovim-ppa/stable PPA (a third-party apt source for one package), the AppImage (needs FUSE, slower to start), Flatpak or snap (a runtime for one tool, against the light-system rule).
- Cost: updates are manual, like Sunshine and ONLYOFFICE. Undo: remove the link and `hash -r`; apt's nvim is still in /usr/bin. The release's `shasum.txt` is a 404; the checksum comes from the `digest` field of GitHub's releases API.

## 2026-11-06: No snap on this desktop; Firefox from Mozilla's apt repo
- Decided: purge snapd and every snap; pin snapd to -10 so a stub package cannot pull it back; install Firefox from packages.mozilla.org (key fingerprint checked, pinned to 1000 so Ubuntu's snap stub never wins).
- Considered: Flatpak (a runtime, against the light-system rule), Firefox tarball (no updates), leaving snap only for Firefox. Chromium has no native Ubuntu package (it is a snap stub), so it was dropped: Brave covers it. The snap `cups` ran beside the apt `cups` and held no queues, so it just went.
- Cost: Firefox updates come from a third-party source. Ubuntu packages that are snap stubs (firefox, chromium-browser, and others later) will not install from Ubuntu.

## 2026-11-06: Chromium from Google's Chrome for Testing, kept up to date by a timer
- Decided: `chromium-update` unpacks the Stable build of Chrome for Testing (storage.googleapis.com, version read from the official JSON) in ~/.local/opt/chromium; a user timer runs it twice a week. Ubuntu's chromium is a snap stub and the xtradeb PPA could not be verified (maintainers anonymous, packages built locally by participants); no package was installed from the PPA.
- Considered: Playwright's Chromium (for tests, no daily profile), Chromium snapshots (tip-of-tree builds, no stable channel), Flatpak (runtime), Google Chrome (not Chromium), Debian's deb (mixes releases).
- Cost: no Sync or Google API keys; no automatic update inside the browser, only the timer. The sandbox works through an AppArmor profile naming only that binary.

## 2026-11-06: Chromium snapshots at the Stable commit, replacing Chrome for Testing (Replaces the entry above)
- Decided: `chromium-update` takes the Chromium project's snapshot closest to, and not newer than, the commit of the current Stable release (chromiumdash gives the position); same timer, AppArmor profile and launcher.
- Why: Chrome for Testing is Chrome-branded (Chrome logo, tray icon, name) and I wanted real Chromium, a lighter and less Google-flavoured browser.
- Cost: snapshots are not signed as a release and are a few commits off Stable; no Sync, no Google API keys. Profile moved to ~/.config/chromium (logins redone).

## 2026-11-26: kitty and Ghostty from Ubuntu's apt, configured like Alacritty
- Decided: install `kitty` (0.45) and `ghostty` (1.3) with `apt --no-install-recommends` (5 packages, about 60 MB) and keep their configs as the dotfiles packages `kitty` and `ghostty`, with the same Catppuccin Mocha, pink accent, font, padding and opacity as `alacritty.toml`. Alacritty stays the default terminal; the new ones are for trying.
- Why: both are in Ubuntu 26.04's universe repos, so they update with the system and need no extra source. I wanted to compare terminals (search, images, how Claude Code's Shift+Enter and image paste behave) without leaving Alacritty.
- Considered: Ghostty from its snap, a Flatpak, a third-party .deb or a build from source (all against the no-snap and light-system rules, and unnecessary with a package in the repo); `theme = catppuccin-mocha` in Ghostty (its accent is rosewater, not pink, so the colours are written out).
- Cost: nothing launches them yet (no rofi entry or dropdown); not tried on screen. Undo: `stow -D -t ~ kitty ghostty` and `apt remove kitty ghostty`.

## 2026-11-26: WezTerm from the nightly .deb, not the stable release, apt repo or Flatpak
- Decided: install `wezterm-nightly.Ubuntu26.04.deb` from the project's GitHub `nightly` release (sha256 from the file next to it) and reuse the `wezterm` dotfiles package, now with the pink cursor and selection and the same Shift/Ctrl+Enter keys as `alacritty.toml`.
- Why: the last stable release is from 2024-02-03 and the project only ships nightlies since; the nightly has a build made for Ubuntu 26.04, one package and no new dependencies.
- Considered: the 2024 stable .deb (nearly three years old, built for older Ubuntu), the AppImage (needs FUSE, slower to start, nothing integrates it), Flatpak (a runtime, against the light-system rule), a build from source (heavy for a terminal I am only trying).
- Cost: updates are manual, like Sunshine and ONLYOFFICE (`gh release download nightly -R wezterm/wezterm -p 'wezterm-nightly.Ubuntu26.04.deb'`, check the sha256, `apt install` it). Nightlies move every day, so a bad build is possible; the previous one is not kept. Undo: `sudo apt remove wezterm-nightly`.

## 2026-11-26: Orca installed to try, with the way out written first
- Decided: install Orca (stablyai/orca v1.4.278, the amd64 `.deb`) and keep `scripts/uninstall-orca.sh` next to it. It runs several Claude Code agents in parallel, each in its own git worktree. This is a trial; I keep it only if it earns its 729 MB.
- Checked before installing: the sha512 matched the project's `latest-linux.yml`; the `postinst` only links `/usr/bin/orca-ide` and sets the setuid bit on Chromium's `chrome-sandbox`; a simulated install brought two packages (`orca-ide`, `at-spi2-core`). A snapshot of `~/.config`, `~/.cache`, `~/.local/share`, the dot-files of `~` and the package list was taken first, so what Orca adds later can be told from what was already there.
- Considered: not installing it and opening several sessions with `claude-new` in separate worktrees (lighter, no new app); the AppImage (287 MB, needs FUSE, nothing integrates it). I installed it anyway because I wanted to see it.
- Concerns I accepted: 729 MB for one app (against the light-system rule); it depends on `xdotool`, `xvfb` and AT-SPI, which suggests it can drive windows and keys, and my own rule says never to simulate input in the live X session, so the first runs should be watched; updates are manual and there is no apt repo; the project is five months old and fast-moving (140k stars, a release a day).
- Undo: `scripts/uninstall-orca.sh` for a dry run, then `--yes` (packages) and `--data` (its user data). It removes only `orca-ide` and `at-spi2-core`, and stops if apt wants to remove anything else. The git worktrees Orca makes inside my repos are removed by hand with `git worktree remove` and `git worktree prune`.

## 2026-11-28: keyboard mouse keys detected with `xinput`, shown as a crosshair of four moving windows
- Decided: `kbd-mouse-watch` reads `xinput test-xi2 --root` and starts `monitor-flash --follow` when the source device is the NEO ERGO's "Mouse"; the crosshair is four thin windows (arms) that are only moved to the pointer every 8 ms, with an empty square at the pointer.
- Considered: `/dev/input/event5` through python-evdev (needs the `input` group and a new package; `zeke` is not in the group); python-xlib (not installed); a ring that closes in on the pointer (dropped: it did not follow the pointer while it moved); one full-screen window redrawn each step (heavier than moving small windows); two long lines without a gap (the pointer was hidden under the crossing).
- Cost: one small package, `xinput`; a process that stays running; it only knows this keyboard by its device name (`DEVICE` in the script, or an argument).
- Open: Super+Ctrl+N is still a second shortcut of Super+N (`greedyView`); the idea is to make it `view` instead (focus the monitor that shows the workspace, no swap). Not decided.

## 2026-11-28: full screen as a switch (`toggleLayouts`) and a `Dev` layout
- Decided: Super+F / Super+Ctrl+F toggle full screen over the current layout and a second press returns to it; `Full` leaves the Super+Space cycle. New layout `Dev` (Super+D): `Mirror (Tall ... 7/10)`, editor 70% on top and terminal 30% below. Layout-changing actions call `leaveFull` first.
- Why: jumping to Full lost the previous layout, and the only way back was cycling. Tried on screen, works well.
- Considered: keeping Full in the cycle with a separate toggle (two ways to the same state, and the layout name would not say whether the switch is on); a `Dev` built with a fixed-size window (breaks with different screens).
- Cost: while the switch is on, `toggleLayouts` ignores layout messages, so every layout action must go through `leaveFull`.

## 2026-12-06: context limits in tokens (100k / 150k), not percent of the window
- Decided: `claude-pick` and `claude-statusline` warn at 100k tokens and suggest a handoff at 150k, and show the count next to the percent. Claude Code reports a 1M window for Sonnet 5.5 (`contextWindow` in `claude -p --output-format json`); the tools had assumed 200k.
- Why: with a 1M window the old 35% / 50% would mean 350k / 500k, far too late: the context degrades long before it fills. A fresh `home` session already starts near 25k tokens.
- Considered: keeping percent and lowering it to 10% / 15% (the same numbers on this model, wrong on any other window); disabling MCP servers and skills in `home` (measured: all MCP together are about 5k tokens, not worth it).
- Cost: the limits are my guess of where quality drops; change `WARN_TOKENS` and `REFRESH_TOKENS` in both scripts if it feels wrong.

## 2026-12-06: "Go to the running session" focuses the open window
- Decided: `claude-pick` finds the window of the terminal attached to the folder's tmux session (tmux client pid, then its ancestors until one owns an X window) and activates it with `xdotool windowactivate`; without an attached window here it opens a new one as before.
- Why: it opened a second window on the same conversation, which is not what "go to" means.
- Considered: searching by window title (breaks when the program changes it); only a notification (does not take me there).
- Cost: needs `xdotool` and a window manager that honours `_NET_ACTIVE_WINDOW`; not seen on screen yet. Focusing sends no keys or clicks.

## 2026-12-06: `zk-` prefix for new personal programs; `zk-wallpaper` on feh
- Decided: new programs I write for myself are named `zk-<name>` (the existing ones, such as `claude-*`, `webapp`, `keybinds`, are not renamed). The first is `zk-wallpaper`: a bash script over `feh` (already installed) with a saved choice per monitor and a rofi picker on Super+u.
- Why: `z`/`zk-<Tab>` lists everything that is mine and the names cannot clash with packages. Nothing needed renaming now.
- Considered: no prefix; `z-` and `zeke-` (zk was chosen); renaming everything with compatibility links (a big change of keys.conf, `.desktop` files, tests and two repos in a live session; can still be done later); one `z` command with subcommands. For the wallpaper: nitrogen (a GTK app for one command), variety (downloads images, too much), a timer that rotates them (not asked for).
- Cost: two naming styles live together until the old ones are renamed, if ever.

## 2026-12-11: `zk-upgrade` script for programs installed by hand, not an apt hook
- Decided: one script, `zk-upgrade`, runs apt and then one small step per hand-installed program (`agy`, Neovim first). Each step is independent and `--check` compares without installing. Neovim is verified against the `digest` of the GitHub release and the previous copy is kept in `nvim-linux-x86_64.old`.
- Why: `apt upgrade` does not know agy, Neovim, Sunshine or the `.deb` files downloaded by hand, and I wanted a single command to remember.
- Considered: a `DPkg::Post-Invoke` apt hook (runs as root, downloads inside apt, a failed download shows up as an apt error, and agy and Neovim live in $HOME); one systemd timer per program like `chromium-update` (right for Chromium, too much machinery for each small tool, and a Neovim minor jump should ask me first).
- Cost: it must be run on purpose (it is not part of `apt upgrade`), and each new program needs its own step; WezTerm, Sunshine and ONLYOFFICE are not covered yet (WezTerm and Sunshine were added the same day, see the next entry).

## 2026-12-11: WezTerm and Sunshine in `zk-upgrade`: how "newer" is decided and what is not restarted
- Decided: both are `.deb` files installed with `sudo apt install ./file` after the sha256 matches the `digest` in GitHub's releases API. Sunshine is newer when `dpkg --compare-versions` says so (the version is in the file name). WezTerm's nightly keeps its tag and only the file changes, so it is newer when its sha256 differs from the `.deb` I installed last, kept in `~/.local/state/zk-upgrade/wezterm.deb`; the one before it stays in `wezterm-previous.deb`. Sunshine's service is not restarted: the command is printed.
- Why: the nightly has no version to compare and the installed package cannot tell me which build it came from; a stored copy answers it and doubles as a rollback. Restarting Sunshine would cut a stream in progress.
- Considered: comparing the build date in `wezterm --version` with the asset's upload time (the version is the commit's date, not the upload's, so it is unreliable); keeping only a stored sha256 (no way back if a nightly is bad); restarting Sunshine from the script (surprising mid-stream).
- Cost: the first run does not know which nightly is installed, so it installs the current one once. Nightlies move every day, so `zk-upgrade` will usually find a new WezTerm and `apt` asks to confirm each time.

## 2026-12-16: Kirigami apps get Catppuccin from `kdeglobals`, not from Kvantum
- Decided: `qt/.config/kdeglobals` is the official Catppuccin Mocha Pink KDE colour scheme (`generated/color-schemes/CatppuccinMochaPink.colors` of catppuccin/kde), stowed like the other configs. `kdeconnect-sms` ignored the theme because Kirigami reads colours through KColorScheme, which reads `kdeglobals`; qt6ct and Kvantum only style classic widgets.
- Why: it is one small file and fixes every Kirigami/KF6 app at once.
- Considered: setting `QT_QUICK_CONTROLS_STYLE` (it changes the control style, not where the colours come from); installing the whole KDE look-and-feel package (needs Plasma pieces this desktop does not have); a per-app wrapper script (one fix per app).
- Cost: if I change flavour or accent, this file must be replaced by hand (the comment in `install-themes.sh` says how). Not confirmed on screen yet.

## 2026-12-16: no phone module and no tray background in Polybar (tried, removed the same day)
- Decided: the bar keeps the KDE Connect indicator in the systray and the original tray settings. I tried a `custom/script` module (name and battery over D-Bus) and a coloured background behind the tray icons, and removed both.
- Why: the module was not wanted next to the indicator that already works; Polybar paints the tray background as a square rectangle that clashes with the round bar, light green hid the white icons, a colour outside Mocha (Latte green) broke the theme, and the tray icons (Claude Code, CopyQ) vanished and came back when the focus changed monitor.
- Considered: pink markers around the tray (not tried); a lighter grey, `surface2` (tried, still square).

## 2026-12-16: grey tray background, `surface1`, with the original spacing
- Decided: `tray-background = surface1` (#45475a) with no padding and no spacing (`tray-padding = 0`, `tray-spacing = 0`, size 16) so the icons form one contiguous strip. This reverses the "no tray background" part of the entry above; the phone module stays out.
- Why: I asked for the tray to stand out; the first try failed because of bigger spacing and size, not because of the grey. Mocha surface1 is visible and keeps the white icons readable.
- Cost: Polybar paints it as a rectangle, not round like the bar; the wider Claude Code icon touches its neighbours.

## 2026-12-19: volume and KDE Connect icons in the tray at login, Sunshine on demand
- Decided: `autostart.sh` starts `pasystray` and `kdeconnect-indicator` (besides `kdeconnectd`), and no longer starts Sunshine. This reverses the 2026-12-16 change that dropped `pasystray` because the bar already shows the volume; the bar's volume module stays.
- Why: I want the volume one click away in the tray and the phone status visible without opening anything; Sunshine only matters when I stream, and it holds ports and CPU the rest of the time.
- Considered: an XDG autostart `.desktop` for each (xmonad under LightDM does not run them, so the script is the one place); enabling the Sunshine unit (its target is never reached here, see 2026-10-31).
- Cost: two more small processes at login; to stream I run `systemctl --user start app-dev.lizardbyte.app.Sunshine.service`.
