# Dotfiles

These are the dotfiles I use on macOS, Linux, and FreeBSD. `make` links the configuration of each tool into place. Cendre, the shared color theme, gives the terminal tools the same look. Configuration that belongs to one OS, or that root owns, stays in its own directory.

## Quick start

You need Git, Make, and the applications that you want to configure. The Makefile links configuration. It does not install the applications.

```bash
git clone git@github.com:wunki/dotfiles.git
cd dotfiles
make
```

### Ubuntu 26.04 workstation

On a clean Ubuntu 26.04 desktop, clone this repository and run the workstation bootstrap:

```bash
sudo apt update
sudo apt install --yes git
git clone https://github.com/wunki/dotfiles.git ~/Code/dotfiles
cd ~/Code/dotfiles
bin/setup-ubuntu
```

If you want to see the planned work first, run `bin/setup-ubuntu --dry-run`. The script installs the core terminal workstation, Neovim, an upstream tmux build under `~/dev/tools/tmux`, the tools that mise manages, the Fish plugins, and the separate `wunki/dot-nvim` configuration. You can run the script again at any time. It does not change the login shell.

Fish comes from its official standalone release. `gh` comes from the official APT repository of GitHub. The bootstrap does not install fonts, terminal emulators, Zed, Sublime Text, Helix, Docker, PostgreSQL, or machine services.

### macOS workstation

Homebrew no longer supports Intel Macs, so the macOS bootstrap doesn't use it. mise installs the command-line tools as prebuilt binaries. GUI apps are installed by hand.

```bash
git clone git@github.com:wunki/dotfiles.git ~/Code/dotfiles
cd ~/Code/dotfiles
bin/setup-macos --check   # see what differs
bin/setup-macos           # xcode, tools, fonts, defaults
make                      # link the configs and scripts such as mise-pick
```

The fonts step installs JetBrains Mono and iA Writer Duospace into `~/Library/Fonts`, because the Zed and terminal configs use them. iA replaced Duospace with iA Writer Duo in 2023, so the script takes Duospace from the last commit of `iaolo/iA-Fonts` that has it. `make zed` also links the `zed` command into `~/.local/bin`.

| File | Contents |
| --- | --- |
| `macos/mise.toml` | macOS command-line tools, linked to `~/.config/mise/conf.d/macos.toml` |
| `macos/defaults.sh` | Keyboard repeat, Dock, Finder, and other `defaults` settings |

In both files, uncommented lines are applied and commented lines are suggestions. `mise-pick` opens the suggested tools in fzf; TAB selects and ENTER uncomments them. `mise-pick --remove` comments tools out again. Run one step with `setup-macos --only tools|fonts|defaults`. The languages in `mise/config.toml` install separately with `mise install`.

`make` applies every user-level target. If you want one tool only, run its target:

```bash
make fish
make ghostty
make gtk
make helix
make tmux
make pi
```

The Linux system targets need `sudo`. `make` never runs them:

```bash
make linux          # keyd and udev
make auto-suspend   # desktop suspend timer
```

## What is here

| Area | Configuration |
| --- | --- |
| Shells | Fish and Zsh, split into shared and OS-specific files |
| Desktop and terminal | GTK 4, GNOME Shell, Ghostty, and tmux |
| Editors | Helix, Zed, and Sublime Text |
| CLI tools | Bat, btop, Delta, eza, fzf, Hunk, Lazygit, and mise |
| AI tools | Cendre theme for Codex and Pi, and image paste over SSH |
| Linux system | keyd remaps, Apple Studio Display access, and automatic suspend |
| Shared repositories | `repo-sync`, which keeps chosen Git repositories the same on every computer |
| Scripts | Tool installers, Neovim URL handling, Wake-on-LAN, and desktop suspend helpers |

### Theme

Cendre is the shared dark palette for Bat, btop, Delta, eza, fzf, Ghostty, GTK 4, GNOME Shell, Helix, Hunk, Lazygit, Pi, and tmux. The earlier tmux themes stay under `tmux/themes/`, so you can switch back later.

Most Cendre files come from the generated extras of the theme. This repository does not change them. The shell and Makefile wiring selects the correct file for each tool.

## Installation targets

```bash
# Shells
make fish
make zsh

# Terminal and editors
make ghostty
make gtk
make helix
make zed
make sublime
make tmux

# CLI tools
make bat
make btop
make delta
make eza
make fzf
make lazygit
make mise
make hunk

# AI tool themes
make codex
make pi

# Scripts in ~/.local/bin
make bin

# Shared repositories (needs Go; see below; not part of `make`)
make repo-sync
```

If `~/.config/btop` is a real directory and not a symlink, `make btop` backs it up before it replaces it. `make delta` enables Delta with Cendre for normal Git diffs. It also adds `git hdiff` and `git hshow`, which open a review in Hunk. If the legacy global `diff.external=difft` override is present, the target removes it. LazyGit keeps its own Difftastic command.

`make gtk` links the GTK 4 overrides into `~/.config/gtk-4.0/gtk.css`. On Linux, it also links the GNOME Shell theme into `~/.themes/cendre`. It selects Cendre through the User Themes extension and keeps the rest of the enabled extensions. The Ubuntu bootstrap installs that extension. After the first installation of the extension, log out once before you expect the shell theme to appear. Restart GTK 4 applications to update their window chrome.

## Shell setup

### Shared tools

Install the tools that you use before you apply the shell configuration.

```bash
# macOS
brew install eza bat fzf zoxide tree autossh mise gitu

# Debian/Ubuntu
sudo apt install eza bat fzf zoxide tree autossh git gh tmux

# Fedora
sudo dnf install eza bat fzf zoxide tree autossh git gh tmux

# Arch
sudo pacman -S eza bat fzf zoxide tree autossh github-cli tmux
```

### Fish

Install [Fisher](https://github.com/jorgebucaran/fisher), the Fish plugin manager. Then install the plugins listed in `fish/fish_plugins`:

```fish
curl -sL https://raw.githubusercontent.com/jorgebucaran/fisher/main/functions/fisher.fish | source
fisher update
```

Run `tide configure` and select the Lean layout with 16 colors. The terminal theme then controls the palette.

### Zsh

`make zsh` links the configuration and clones the plugins (Pure, autosuggestions, fast-syntax-highlighting, autopair) into `~/.zsh`; run it again to update them. On macOS, `setup-macos --only tools` installs the tools the config uses (bat, eza, gh, gitu, Neovim, tmux, zoxide) through mise.

### mise-managed CLIs

Global npm CLIs use the npm backend of mise, not the deprecated default package files of Node. The CLIs then keep working when Node upgrades.

```bash
mise use -g \
  'npm:hunkdiff@latest' \
  'npm:@earendil-works/pi-coding-agent@latest'
mise install
mise reshim
```

## AI coding tools

Agent instructions, skills, and Pi config live in the private `petar-skills` repository. Clone it to `~/Code/petar-skills` and run `make` there; on a machine set up before the move, run it once after pulling this repository to replace the old links. This repository only installs the Cendre theme for Codex (`make codex`) and links the Pi themes (`make pi`).

### Image paste over SSH

CleanShot X copies a local macOS path together with the screenshot. That path does not exist on an SSH host. [cc-clip](https://github.com/ShunmeiCho/cc-clip) sends the clipboard image through an SSH reverse tunnel instead. The tmux binding then writes the image to a real remote path and pastes that path into the active pane.

Install the local pieces on the Mac:

```bash
brew install pngpaste
curl -fsSL https://raw.githubusercontent.com/ShunmeiCho/cc-clip/main/scripts/install.sh | sh
cc-clip service install
```

Add the tunnel to the named host in `~/.ssh/config`:

```sshconfig
Host desktop
  RemoteForward 18339 127.0.0.1:18339
  ControlMaster no
  ControlPath none
```

Deploy only the remote clipboard transport. The `--claude` target installs the `xclip` shim that Claude Code and Pi use. It does not make the tmux path specific to Claude. `--no-notify` skips the agent notification integrations. cc-clip still creates a session ID that it uses for image-transfer notifications. If you want all notifications off, remove that file after every connect or redeploy:

```bash
cc-clip connect desktop --claude --no-notify
ssh desktop 'rm -f ~/.cache/cc-clip/session.id ~/.cache/cc-clip/notify.nonce'
```

Apply the tmux configuration on the remote:

```bash
ssh desktop
cd ~/Code/dotfiles
make tmux
tmux source-file ~/.tmux.conf
```

Copy an image in CleanShot X. Then press `Ctrl-h Shift-I` inside the remote tmux session. The binding is active when tmux has `SSH_CONNECTION`. It runs `cc-clip paste --out-dir /tmp/screenshots` and pastes the remote path into the current pane. Codex and other CLIs that accept image paths can read the file without Xvfb or `DISPLAY`. Pi can also use its normal `Ctrl+V` path through the installed `xclip` shim.

The Mac daemon listens only on `127.0.0.1:18339`. SSH exposes it on the loopback interface of the remote. The token in `~/.cache/cc-clip/session.token` authenticates each request. cc-clip does not select the server. The SSH `Host` block creates the tunnel, and the `cc-clip paste` process writes the file on the remote host that runs it.

Keep an SSH connection open while you use the binding. A tmux session can survive a disconnect, but the reverse tunnel cannot. The first live SSH connection owns port `18339`. A second connection can report `remote port forwarding failed for listen port 18339` and still use the tunnel of the first connection.

## Shared repositories

`repo-sync` keeps the Git repositories I pick the same on every computer, uncommitted work included. [Syncthing](https://syncthing.net) copies the files over Tailscale, and `sam`, a server that is always on, sits in the middle.

```bash
repo-sync add ~/Code/tonen   # start syncing a repository
repo-sync status             # sync state, conflicts, and differences with Git
repo-sync remove tonen       # stop syncing; the files stay on both sides
```

[`repo-sync/config`](repo-sync/config) sets the server and the default folders: `~/Code` on the Macs and `~/code` on `sam`. Subfolders stay the same, so `~/Code/bitebottom/site` becomes `~/code/bitebottom/site` on `sam`. A repository from outside `~/Code` goes directly into `~/code`. To put one repository somewhere else, name the place:

```bash
repo-sync add ~/Work/site ~/work/site   # here ~/Work/site, on sam ~/work/site
repo-sync join site ~/Work/site         # on another Mac
```

The folders only decide where new repositories go; the ones that already sync stay where they are. The other commands use only a repository's own name, such as `site`, so two with the same name can't both sync.

`add` also changes three settings in the repository's own Git config, so that Git on two computers can share one `.git`: `core.checkStat`, `core.trustctime` and `gc.pruneExpire`. `remove` leaves those and `.stignore` in place. If another computer still shares the repository, don't delete its files on `sam`: that deletes them there too. To get it back, move the local copy away and run `repo-sync join`. If no computer shares it any more, move or delete its files on `sam`, then `add` it again.

**Use a repository on one computer at a time**, coding agents included, and let `repo-sync status` reach 100% before you switch. `.git` syncs as ordinary files, so two computers that commit at the same moment can damage it. `sam` keeps replaced and deleted files in `.stversions` for 30 days.

What Git ignores stays local. That includes most `.env` files, and `repo-sync add` lists the ones it leaves behind. Syncthing reads ignore rules differently from Git, so `repo-sync` writes a `.stignore` from every `.gitignore` in the repository. A background job rewrites it when a `.gitignore` changes, here or on another computer, and logs to `~/Library/Logs/repo-sync.log`. When `.stignore` is deleted, for example by `git clean -x`, Syncthing stops until the job has restored it. A file that reached `sam` before a rule ignored it stays there until you delete it. After a change to the global gitignore, run `repo-sync refresh`.

Tailscale and Syncthing encrypt everything on its way. `sam` stores the repositories as ordinary files, so whoever gets into `sam` can read them.

`add` refuses repositories with submodules or other repositories inside. One that you clone inside later stops syncing within seconds, and `status` names it, but files sent before that stay on `sam`, even ones its own `.gitignore` ignores.

`repo-sync` is only for Git repositories. My notes in `~/Notes` are a plain Syncthing folder, shared through `sam` as `~/notes`. Nothing in it is ignored except files that macOS and Emacs make for one computer, and `repo-sync status` doesn't show it; Syncthing's own page does.

### Another Mac

The Mac needs Go, Tailscale, this repository, an `ssh sam` that works without a password prompt, and Syncthing. Install the [Syncthing app](https://github.com/syncthing/syncthing-macos/releases), open it, and let it start at login. Homebrew's `syncthing` service works too.

```bash
make repo-sync               # build the tool and start the background job
repo-sync setup              # connect Syncthing to sam
repo-sync join tonen         # fetch a repository into the same subfolder of ~/Code
```

`join` refuses a folder that already has files in it, so move an old clone away first. It sends no file contents from the new Mac until the repository is complete and its ignore rules are in place, so don't work in the folder before that. If it stops halfway, run it again. What Git ignores does not come along, so copy `.env` files and install packages yourself. Don't accept a shared folder in Syncthing's own page: nothing filters ignored files there.

### Syncthing settings

`repo-sync setup` applies these settings on a Mac and adds that Mac to `sam`. On `sam` itself they are set by hand:

| Setting | Value | Reason |
| --- | --- | --- |
| Listen address | `tcp://<Tailscale IP>:22000` | Only Tailscale can reach it |
| Global and local discovery, relays, NAT traversal | Off | No traffic outside Tailscale |
| Device address | `tcp://<Tailscale IP of the other side>:22000` | Discovery is off |
| Folder default `fsWatcherDelayS` | `0.3` | Sends a change after 0.3 seconds, not 10 |
| Folder default `pullerDelayS` | `0.1` | Fetches a change after 0.1 seconds, not 1 |
| Folder default versioning, on `sam` only | Staggered, 30 days | Keeps replaced and deleted files in `.stversions` |

### Admin pages

Every device on my Tailscale network can open Syncthing's admin page at `https://<computer>.<tailnet>.ts.net:8384`, without a password. The normal https port stays free for websites. On `sam` the page is a private socket, served with:

```bash
sudo tailscale serve --bg --https=8384 unix:/home/petar/.local/state/syncthing/gui.sock
```

On a Mac, `repo-sync setup` does this. If Tailscale refuses, an administrator has to run `sudo tailscale set --operator=<user>` once, and then `repo-sync setup` again.

## Neovim URL handler

Neovim itself is configured in a separate repository. This repository contains the macOS and tmux integration that opens a stack trace from the browser in the correct Neovim process.

`nvs` starts Neovim with a socket at `/tmp/nvim-$SESSION_NAME`. A registered `nvim://` handler sends the file to that socket, selects the matching tmux pane, and focuses Ghostty. If the socket is not available, the handler opens a new Ghostty window instead.

Apply the scripts first:

```bash
make bin
```

The URL handler app lives at `~/Applications/Nvim URL Handler.app` and must register the `nvim` URL scheme. Its AppleScript source is `bin/NvimURLHandler.applescript`. The Makefile does not create the app and does not register the URL.

Add the editor URL to the `.mise.toml` of the project:

```toml
[env]
_.source = "~/.local/bin/mise-tmux-session"
PLUG_EDITOR = "nvim://file/__FILE__:__LINE__?tmux-session={{ env.TMUX_SESSION_NAME }}"
```

Start Neovim with `nvs` inside tmux.

## GNOME input settings

This section records the keyboard repeat, mouse movement, and scrolling values that I use on the Ubuntu workstation.

### Keyboard repeat

GNOME stores the keyboard repeat values in dconf, its settings database, and not in a dotfile. You must apply these values on each machine.

| Key | Meaning |
| --- | --- |
| `repeat-interval` | Milliseconds between repeated characters. A lower value is faster. Use `1` or higher, because `0` can break the Wayland login. |
| `delay` | Delay before the repeat starts. If normal taps produce double characters, raise it. |

My current values give about 55 repeated characters per second, and normal taps stay reliable:

```bash
gsettings set org.gnome.desktop.peripherals.keyboard repeat-interval 18
gsettings set org.gnome.desktop.peripherals.keyboard delay 200
```

The changes apply at once. The GNOME defaults are `repeat-interval 30` and `delay 500`.

### Interface font size

Chromium-based browsers such as Helium draw their tabs and menus with the GNOME interface font. At 200% scale the default `Ubuntu Sans 11` makes them much larger than on macOS, so I use one point less:

```bash
gsettings set org.gnome.desktop.interface font-name 'Ubuntu Sans 10'
```

GTK apps change at once. Restart Helium to pick it up.

### Notification banner position

GNOME shows notification banners at the top center and has no setting to move them. The Just Perfection extension adds one and stores it in dconf. Install the extension on each machine, then apply the setting.

```bash
gsettings --schemadir ~/.local/share/gnome-shell/extensions/just-perfection-desktop@just-perfection/schemas \
  set org.gnome.shell.extensions.just-perfection notification-banner-position 2
```

The values are `0` top left, `1` top center (default), `2` top right, `3` bottom left, `4` bottom center, and `5` bottom right. The change applies at once.

### MX Master 4 cursor and scrolling

Let the Linux HID++ driver manage the wheel resolution of the MX Master 4. If you force `Scroll Wheel Resolution` on in Solaar, the movement is smooth but much too fast. Solaar and the kernel then both try to control the same device setting.

Install Solaar, the Logitech device manager for Linux. Then refresh the permissions of the Bolt receiver that is already connected. If you can disconnect the mouse safely, you can also unplug and replug the receiver after the installation. The result is the same.

```bash
sudo apt install solaar
sudo udevadm control --reload-rules
sudo udevadm trigger --action=add --subsystem-match=hidraw
udevadm settle
```

Open Solaar. Click the icon at the right edge of `Scroll Wheel Resolution` until its mode reads `Ignore this setting`. This is the default for new devices. After you change the mode, turn the mouse off and on, so that the kernel can reset the wheel.

Make sure that Solaar will not touch the setting:

```bash
rg _sensitive ~/.config/solaar/config.yaml
```

The result must include `hires-smooth-resolution: ignore`. The nearby `hires-smooth-resolution: true` or `false` line records the last value that Solaar saw. It does not override the device while the sensitivity mode is `ignore`.

Firefox already enables smooth scrolling and mass-spring-damper physics. Keep `mousewheel.default.delta_multiplier_y` at its default value of `100`. A higher value makes each wheel movement travel farther. If scrolling becomes too fast again, make sure that the Solaar mode is still `ignore`, turn the mouse off and on, and reset that Firefox preference from `about:config`.

The current baseline keeps pointer movement responsive on the 5K display and does not change the wheel behavior:

| Setting | Value | Reason |
| --- | --- | --- |
| Connection | Logi Bolt receiver | Exposes the mouse to Solaar and avoids Bluetooth-specific configuration differences. |
| Sensitivity | 1200 DPI | A 20% increase over the 1000 DPI default of Logitech. Set `Sensitivity (DPI)` in Solaar. |
| GNOME acceleration | Default profile, speed `0.573` | Keeps adaptive acceleration and fine control. Raise the DPI before you push the desktop speed slider further. |
| Natural scrolling | On | Matches the macOS content direction. |
| Wheel resolution | Ignore in Solaar | Leaves smooth scrolling to the Linux HID++ driver. |
| Wheel mode | Ratcheted, torque `75`, switch speed `12` | Keeps clear steps and keeps the physical free-spin toggle. These values are about feel, not tracking accuracy. |
| Wheel diversion | Off | Sends standard wheel events directly to applications. |
| Haptic feedback | `60` | Current preference. It does not affect pointer or wheel tracking. |

Logitech supports 200 to 8000 DPI in steps of 50 DPI. When you tune further, change the DPI in steps of 50 to 100 points. Change one layer at a time, so that you can judge the result.

## Linux system configuration

Most targets link files into the home directory of the current user. The Linux system configuration lives under `linux/` and has its own installation targets, because it writes to `/etc` or `/usr/local`.

```text
linux/
  keyd/default.conf                                      -> /etc/keyd/default.conf
  systemd/auto-suspend-monitor/auto-suspend-monitor      -> /usr/local/sbin/auto-suspend-monitor
  systemd/auto-suspend-monitor/auto-suspend-monitor.*    -> /etc/systemd/system/
  udev/50-apple-studio-display.rules                     -> /etc/udev/rules.d/50-apple-studio-display.rules
```

```bash
make linux          # keyd and udev
make keyd           # keyboard remaps and Studio Display brightness keys
make udev           # Studio Display brightness access and speaker level
make auto-suspend   # automatic desktop suspend
```

### Automatic suspend

`make auto-suspend` installs a systemd timer that checks for activity once per minute. If there is no active session for 30 minutes, it suspends the desktop.

Active SSH, Tailscale SSH, Zed remote, console, and non-idle graphical sessions reset the countdown. Sessions stuck in `closing` do not. Sleep and idle inhibitors prevent the suspend.

Before the suspend, the monitor writes `~/.cache/dotfiles-desktop-sleep/slept-at`.

The installer needs `shellcheck`, Python 3, and `runuser`. It validates the monitor, installs root-owned copies, reloads systemd, and enables the timer.

```bash
systemctl status auto-suspend-monitor.timer
journalctl -t auto-suspend-monitor
```

### Waking and sleeping the desktop remotely

The desktop dual-boots Windows (`desktop-win`) and Ubuntu (`desktop-unix`). `desktop` finds out which one is running:

```bash
desktop wake    # Wake-on-LAN through the Pi, then wait for either OS's SSH
desktop sleep   # suspend whichever OS is running
```

`desktop wake` sends the packet from the Pi, because Wake-on-LAN only travels on the home network. It reports how long the machine slept: on Ubuntu from the timestamp above, which `desktop sleep` also writes, and on Windows from the resume event Windows logs. `desktop sleep` waits until SSH stops answering, so a suspend that didn't happen shows up as an error.

On Windows, `desktop sleep` starts the suspend through WMI, because Windows ends every process an SSH session started when the session closes. Windows must expose S3 sleep, and its Ethernet adapter must be armed for wake.

### Apple Studio Display brightness

The Studio Display has no `/sys/class/backlight` device and does not support DDC/CI. Brightness is available through the USB HID protocol of Apple with [`asdcontrol`](https://github.com/nikosdion/asdcontrol), installed at `/usr/local/bin/asdcontrol`.

- `bin/asd-brightness` supports `up`, `down`, and `get`, with a step of 6%.
- `linux/udev/50-apple-studio-display.rules` exposes `/dev/apple-studio-display` with access for the `users` group. It targets USB interface 07, the brightness HID of the display.
- `linux/keyd/default.conf` maps the `F15` and `F14` events of the keyboard to `asd-brightness`. This works outside the desktop environment and does not need `sudo` at runtime.

Install both pieces with `make keyd udev` or `make linux`. To change the step size, change `STEP` in `bin/asd-brightness`.

### Apple Studio Display speakers

WirePlumber drives the Studio Display speakers with a soft mixer, so the GNOME slider is their only volume control. PipeWire therefore never touches the hardware `PCM` level of the display, and a level that `alsactl` saved low stays low, with no sign in GNOME. The same udev rule sets that level to full scale each time the display connects. To check it, run `amixer -c Display sget PCM`. The level should read 127.

## Troubleshooting

### A target did not create its symlink

Make sure that you can write to the destination, then run the target again. Some targets back up an existing real directory instead of replacing it without notice.

### Fish plugins are missing

Install Fisher, run `fisher update`, and restart Fish.

### Cendre is not active

Make sure that the configuration directory of the tool points into this repository. For Bat, run `bat cache --build` after you add or update the theme.

### An OS-specific Fish file did not load

Run `status buildinfo` and compare its target with the cases in `fish/config.fish`.

## License

MIT. See [LICENSE](LICENSE).
