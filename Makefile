DOTFILES	:= $(patsubst %/,%,$(dir $(abspath $(lastword $(MAKEFILE_LIST)))))
CONFIG_DIR	:= ${HOME}/.config
GNOME_EXTENSIONS_DIR := $(HOME)/.local/share/gnome-shell/extensions
APPLICATION_SHORTCUTS_UUID := application-shortcuts@wunki
APPLICATION_SHORTCUTS_DIR := $(DOTFILES)/gnome-shell/$(APPLICATION_SHORTCUTS_UUID)
UNAME		:= $(shell uname -s)

# User-level targets included in `make`.
APP_TARGETS := fish zsh bat btop delta eza fzf helix ghostty gtk hunk zed sublime tmux bin lazygit mise codex pi applications wireplumber

.PHONY: all
all: $(APP_TARGETS)
	@echo "All user-level dotfiles linked."

.PHONY: $(APP_TARGETS) repo-sync print-% ensure-config-dir setup-clojure-lsp setup-neil setup-neovim setup-ubuntu setup-macos

# --- Application configuration ---

# Move a real file or directory aside before replacing it with a symlink.
define backup_real_path
	@if [ -e "$(1)" ] && [ ! -L "$(1)" ]; then \
		backup="$(1).bak.$$(date +%Y%m%d%H%M%S)"; \
		mv "$(1)" "$$backup"; \
		echo "Backed up existing $(2) to $$backup"; \
	fi
endef

ensure-config-dir:
	@echo "Ensuring $(CONFIG_DIR) exists..."
	@mkdir -p $(CONFIG_DIR)

fish: ensure-config-dir
	@echo "Linking fish configuration..."
	@ln -fns $(DOTFILES)/fish $(CONFIG_DIR)/fish
	@echo "Fish linked. Run 'fisher update' to install the plugins in fish_plugins."

# Plugins that zsh/zshrc sources from ~/.zsh, as <directory>=<repository>.
ZSH_PLUGINS := \
	zsh-autosuggestions=https://github.com/zsh-users/zsh-autosuggestions.git \
	fast-syntax-highlighting=https://github.com/zdharma-continuum/fast-syntax-highlighting.git \
	zsh-autopair=https://github.com/hlissner/zsh-autopair.git \
	pure=https://github.com/sindresorhus/pure.git

zsh: eza fzf
	@echo "Linking zsh configuration..."
	@ln -fns $(DOTFILES)/zsh/zshrc $(HOME)/.zshrc
	@mkdir -p $(HOME)/.zsh/cache
	@for plugin in $(ZSH_PLUGINS); do \
		name=$${plugin%%=*}; url=$${plugin#*=}; dir="$(HOME)/.zsh/$$name"; \
		if [ -d "$$dir/.git" ]; then \
			git -C "$$dir" pull --quiet --ff-only || echo "  Could not update $$name"; \
		else \
			git clone --quiet --depth 1 "$$url" "$$dir" && echo "  Installed $$name" || echo "  Could not install $$name"; \
		fi; \
	done
ifeq ($(UNAME),Darwin)
	@ln -fns $(DOTFILES)/zsh/zshrc.mac $(HOME)/.zshrc.mac
	@echo "ZSH linked (including macOS specific file)."
else
	@echo "ZSH linked."
endif

bat: ensure-config-dir
	@echo "Linking bat configuration..."
	@ln -fns $(DOTFILES)/bat $(CONFIG_DIR)/bat
	@if command -v bat >/dev/null 2>&1; then \
		bat cache --build; \
		echo "Bat linked and theme cache rebuilt."; \
	else \
		echo "Bat linked; install bat to build the theme cache."; \
	fi

btop: ensure-config-dir
	@echo "Linking btop configuration..."
	$(call backup_real_path,$(CONFIG_DIR)/btop,btop configuration)
	@ln -fns $(DOTFILES)/btop $(CONFIG_DIR)/btop
	@echo "btop linked."

delta: ensure-config-dir
	@echo "Linking Delta configuration..."
	@ln -fns $(DOTFILES)/delta $(CONFIG_DIR)/delta
	@if command -v git >/dev/null 2>&1; then \
		if [ "$$(git config --global --get diff.external)" = "difft" ]; then \
			git config --global --unset-all diff.external; \
		fi; \
		for config_file in cendre.gitconfig git.gitconfig; do \
			config_path="~/.config/delta/$$config_file"; \
			git config --global --get-all include.path | grep -Fxq "$$config_path" || \
				git config --global --add include.path "$$config_path"; \
		done; \
	fi
	@echo "Delta linked and enabled with Cendre in the global Git configuration."

eza: ensure-config-dir
	@echo "Linking eza theme..."
	@ln -fns $(DOTFILES)/eza $(CONFIG_DIR)/eza
	@echo "eza linked."

fzf: ensure-config-dir
	@echo "Linking fzf theme..."
	@ln -fns $(DOTFILES)/fzf $(CONFIG_DIR)/fzf
	@echo "fzf linked."

helix: ensure-config-dir
	@echo "Linking helix configuration..."
	$(call backup_real_path,$(CONFIG_DIR)/helix,helix configuration)
	@ln -fns $(DOTFILES)/helix $(CONFIG_DIR)/helix
	@echo "Helix linked."

ghostty: ensure-config-dir
	@echo "Linking ghostty configuration..."
	@ln -fns $(DOTFILES)/ghostty $(CONFIG_DIR)/ghostty
	@echo "Ghostty linked."

gtk: ensure-config-dir
	@echo "Linking GTK 3 and GTK 4 Cendre theme overrides..."
	@mkdir -p $(CONFIG_DIR)/gtk-3.0 $(CONFIG_DIR)/gtk-4.0
	@ln -fns $(DOTFILES)/gtk-3.0/gtk.css $(CONFIG_DIR)/gtk-3.0/gtk.css
	@ln -fns $(DOTFILES)/gtk-4.0/gtk.css $(CONFIG_DIR)/gtk-4.0/gtk.css
ifeq ($(UNAME),Linux)
	@echo "Linking Cendre GNOME Shell theme..."
	@mkdir -p $(HOME)/.themes
	$(call backup_real_path,$(HOME)/.themes/cendre,GNOME Shell theme)
	@ln -fns $(DOTFILES)/gnome-shell/cendre $(HOME)/.themes/cendre
	@echo "Linking GNOME application shortcuts extension..."
	@glib-compile-schemas $(APPLICATION_SHORTCUTS_DIR)/schemas
	@mkdir -p $(GNOME_EXTENSIONS_DIR)
	$(call backup_real_path,$(GNOME_EXTENSIONS_DIR)/$(APPLICATION_SHORTCUTS_UUID),application shortcuts extension)
	@ln -fns $(APPLICATION_SHORTCUTS_DIR) $(GNOME_EXTENSIONS_DIR)/$(APPLICATION_SHORTCUTS_UUID)
	@if command -v gsettings >/dev/null 2>&1 && \
		gsettings list-schemas | grep -Fxq org.gnome.shell.extensions.user-theme; then \
		enabled="$$(gsettings get org.gnome.shell enabled-extensions)"; \
		for uuid in user-theme@gnome-shell-extensions.gcampax.github.com $(APPLICATION_SHORTCUTS_UUID); do \
			if ! printf '%s\n' "$$enabled" | grep -Fq "'$$uuid'"; then \
				case "$$enabled" in \
					"@as []"|"[]") enabled="['$$uuid']" ;; \
					*) enabled="$${enabled%]}"; enabled="$$enabled, '$$uuid']" ;; \
				esac; \
			fi; \
		done; \
		gsettings set org.gnome.shell enabled-extensions "$$enabled"; \
		gsettings set org.gnome.shell.extensions.user-theme name cendre; \
		echo "GNOME Shell configured; log out once if an extension was just installed."; \
	else \
		echo "GNOME Shell theme linked but inactive; install gnome-shell-extension-user-theme."; \
	fi
endif
	@echo "GTK 3, GTK 4 and GNOME Shell Cendre themes linked."

hunk: ensure-config-dir
	@echo "Linking Hunk configuration..."
	@mkdir -p $(CONFIG_DIR)/hunk
	@ln -fns $(DOTFILES)/hunk/config.toml $(CONFIG_DIR)/hunk/config.toml
	@echo "Hunk linked."

zed: ensure-config-dir
	@echo "Linking zed configuration..."
	$(call backup_real_path,$(CONFIG_DIR)/zed,Zed configuration)
	@ln -fns $(DOTFILES)/zed $(CONFIG_DIR)/zed
ifeq ($(UNAME),Darwin)
	@if [ -x "/Applications/Zed.app/Contents/MacOS/cli" ]; then \
		mkdir -p $(HOME)/.local/bin; \
		ln -fns "/Applications/Zed.app/Contents/MacOS/cli" $(HOME)/.local/bin/zed; \
		echo "Zed linked, with the zed command in ~/.local/bin."; \
	else \
		echo "Zed linked; install Zed.app to get the zed command."; \
	fi
else
	@echo "Zed linked."
endif

sublime:
	@echo "Installing Sublime Text configuration..."
ifeq ($(UNAME),Darwin)
	@user_dir="$(HOME)/Library/Application Support/Sublime Text/Packages/User"; \
		mkdir -p "$$user_dir"; \
		for file in \
			"Preferences.sublime-settings" \
			"Package Control.sublime-settings" \
			"LanguageServers.sublime-settings" \
			"ayu-dark.sublime-theme" \
			"Default (OSX).sublime-keymap"; do \
			destination="$$user_dir/$$file"; \
			if [ -L "$$destination" ]; then unlink "$$destination"; fi; \
			install -m 0644 "$(DOTFILES)/sublime/$$file" "$$destination"; \
		done
	@mkdir -p $(HOME)/.local/bin
	@ln -fns "/Applications/Sublime Text.app/Contents/SharedSupport/bin/subl" $(HOME)/.local/bin/subl
else
	@user_dir="$(CONFIG_DIR)/sublime-text/Packages/User"; \
		mkdir -p "$$user_dir"; \
		for file in \
			"Preferences.sublime-settings" \
			"Package Control.sublime-settings" \
			"LanguageServers.sublime-settings" \
			"ayu-dark.sublime-theme"; do \
			destination="$$user_dir/$$file"; \
			if [ -L "$$destination" ]; then unlink "$$destination"; fi; \
			install -m 0644 "$(DOTFILES)/sublime/$$file" "$$destination"; \
		done
endif
	@echo "Sublime Text configuration installed."

tmux: ensure-config-dir
	@echo "Linking tmux configuration..."
	@ln -fns $(DOTFILES)/tmux $(CONFIG_DIR)/tmux
	@ln -fns $(CONFIG_DIR)/tmux/tmux.conf $(HOME)/.tmux.conf
	@echo "tmux linked."

lazygit:
	@echo "Linking lazygit configuration..."
ifeq ($(UNAME),Darwin)
	@mkdir -p $(HOME)/Library/Application\ Support
	@ln -fns $(DOTFILES)/lazygit $(HOME)/Library/Application\ Support/lazygit
else
	@mkdir -p $(CONFIG_DIR)
	@ln -fns $(DOTFILES)/lazygit $(CONFIG_DIR)/lazygit
endif
	@echo "Lazygit linked."

mise: ensure-config-dir
	@echo "Linking mise configuration..."
	@mkdir -p $(CONFIG_DIR)/mise
	@ln -fns $(DOTFILES)/mise/config.toml $(CONFIG_DIR)/mise/config.toml
ifeq ($(UNAME),Darwin)
	@mkdir -p $(CONFIG_DIR)/mise/conf.d
	@ln -fns $(DOTFILES)/macos/mise.toml $(CONFIG_DIR)/mise/conf.d/macos.toml
	@echo "Mise linked (including macOS tools)."
else
	@echo "Mise linked."
endif

bin:
	@echo "Linking bin scripts to ~/.local/bin..."
	@mkdir -p $(HOME)/.local/bin
	@for link in $(HOME)/.local/bin/*; do \
		if [ -L "$$link" ]; then \
			target=$$(readlink "$$link"); \
			case "$$target" in \
				$(DOTFILES)/bin/*) \
					if [ ! -e "$$target" ]; then \
						rm "$$link"; \
						echo "  Removed stale $$(basename "$$link")"; \
					fi; \
					;; \
			esac; \
		fi; \
	done
	@for f in $(DOTFILES)/bin/*; do \
		if [ -x "$$f" ] && [ -f "$$f" ]; then \
			name=$$(basename "$$f"); \
			name=$${name%.*}; \
			ln -fns "$$f" "$(HOME)/.local/bin/$$name"; \
			echo "  Linked $$name"; \
		fi \
	done
	@echo "Bin scripts linked."

# Not part of `make`: only computers that share repositories need this job.
repo-sync: bin
	@echo "Building repo-sync..."
	@cd $(DOTFILES)/repo-sync && go build -o $(HOME)/.local/bin/repo-sync .
	@mkdir -p $(CONFIG_DIR)/repo-sync
	@ln -fns $(DOTFILES)/repo-sync/config $(CONFIG_DIR)/repo-sync/config
ifeq ($(UNAME),Darwin)
	@echo "Installing the repo-sync background job..."
	@mkdir -p $(HOME)/Library/LaunchAgents
	@ln -fns $(DOTFILES)/launchd/repo-sync-watch.plist $(HOME)/Library/LaunchAgents/dotfiles.repo-sync-watch.plist
	@launchctl bootout gui/$$(id -u)/dotfiles.repo-sync-watch 2>/dev/null || true
	@launchctl bootstrap gui/$$(id -u) $(HOME)/Library/LaunchAgents/dotfiles.repo-sync-watch.plist
	@echo "repo-sync job running. Log: ~/Library/Logs/repo-sync.log"
else
	@echo "The repo-sync background job is only set up for macOS."
endif

# Agent instructions, skills, and Pi config live in petar-skills, which links
# itself. Only the Cendre theme wiring for Codex and Pi stays here.
codex:
	@echo "Installing Codex theme..."
	@$(DOTFILES)/codex/install-theme
	@echo "Codex theme installed."

pi:
	@echo "Linking Pi themes..."
	@mkdir -p $(HOME)/.pi/agent
	$(call backup_real_path,$(HOME)/.pi/agent/themes,Pi themes)
	@ln -fns $(DOTFILES)/pi/agent/themes $(HOME)/.pi/agent/themes
	@echo "Pi themes linked."

# --- Linux system configuration ---
#
# These root-owned targets only run on Linux and are not part of `make`.
# Source files live under linux/<tool>/; each target names its destination.

.PHONY: linux
linux: keyd udev
	@echo "Linux system configuration linked."

# Suspend this desktop after 30 minutes without an active session.
# systemd runs the monitor as root, so install root-owned copies.
.PHONY: auto-suspend
auto-suspend:
ifeq ($(UNAME),Linux)
	@command -v shellcheck >/dev/null || { echo "shellcheck is required." >&2; exit 1; }
	@command -v python3 >/dev/null || { echo "python3 is required." >&2; exit 1; }
	@command -v runuser >/dev/null || { echo "runuser is required." >&2; exit 1; }
	@shellcheck $(DOTFILES)/linux/systemd/auto-suspend-monitor/auto-suspend-monitor
	@echo "Installing automatic suspend monitor (requires sudo)..."
	@sudo install -d -o root -g root -m 0755 /usr/local/sbin /etc/systemd/system
	@sudo install -o root -g root -m 0755 $(DOTFILES)/linux/systemd/auto-suspend-monitor/auto-suspend-monitor /usr/local/sbin/auto-suspend-monitor
	@sudo install -o root -g root -m 0644 $(DOTFILES)/linux/systemd/auto-suspend-monitor/auto-suspend-monitor.service /etc/systemd/system/auto-suspend-monitor.service
	@sudo install -o root -g root -m 0644 $(DOTFILES)/linux/systemd/auto-suspend-monitor/auto-suspend-monitor.timer /etc/systemd/system/auto-suspend-monitor.timer
	@sudo systemctl daemon-reload
	@sudo systemctl enable auto-suspend-monitor.timer
	@sudo systemctl restart auto-suspend-monitor.timer
	@echo "Automatic suspend monitor installed and enabled."
else
	@echo "auto-suspend target is Linux-only; skipping on $(UNAME)."
endif

# Install keyd remaps and Apple Studio Display brightness keys.
# `bin` runs first because F15/F14 call asd-brightness from ~/.local/bin.
.PHONY: keyd
keyd: bin
ifeq ($(UNAME),Linux)
	@echo "Linking keyd configuration to /etc/keyd (requires sudo)..."
	@sudo ln -fns $(DOTFILES)/linux/keyd/default.conf /etc/keyd/default.conf
	@sudo sh -c 'keyd reload 2>/dev/null || keyd.rvaiya reload 2>/dev/null || systemctl restart keyd'
	@echo "keyd linked and reloaded."
else
	@echo "keyd target is Linux-only; skipping on $(UNAME)."
endif

# Expose /dev/apple-studio-display and grant asdcontrol access.
.PHONY: udev
udev:
ifeq ($(UNAME),Linux)
	@echo "Linking udev rules to /etc/udev/rules.d (requires sudo)..."
	@sudo ln -fns $(DOTFILES)/linux/udev/50-apple-studio-display.rules /etc/udev/rules.d/50-apple-studio-display.rules
	@sudo udevadm control --reload-rules
	@sudo udevadm trigger --action=add --subsystem-match=usbmisc
	@echo "udev rules linked and reloaded."
else
	@echo "udev target is Linux-only; skipping on $(UNAME)."
endif

# User-level .desktop overrides (e.g. Slack with native Wayland flags).
applications:
ifeq ($(UNAME),Linux)
	@echo "Linking application launcher overrides..."
	@mkdir -p $(HOME)/.local/share/applications
	@ln -fns $(DOTFILES)/linux/applications/slack.desktop $(HOME)/.local/share/applications/slack.desktop
	@update-desktop-database $(HOME)/.local/share/applications 2>/dev/null || true
	@echo "Application launcher overrides linked."
else
	@echo "applications target is Linux-only; skipping on $(UNAME)."
endif

# Expose one clearly named playback node for each USB audio device.
wireplumber: ensure-config-dir
ifeq ($(UNAME),Linux)
	@echo "Linking WirePlumber configuration..."
	$(call backup_real_path,$(CONFIG_DIR)/wireplumber,WirePlumber configuration)
	@ln -fns $(DOTFILES)/wireplumber $(CONFIG_DIR)/wireplumber
	@echo "Linking ALSA card profiles..."
	$(call backup_real_path,$(CONFIG_DIR)/alsa-card-profile,ALSA card profiles)
	@ln -fns $(DOTFILES)/alsa-card-profile $(CONFIG_DIR)/alsa-card-profile
	@echo "WirePlumber linked. Restart WirePlumber to apply audio device rules."
else
	@echo "wireplumber target is Linux-only; skipping on $(UNAME)."
endif

# --- Tool installers ---

setup-ubuntu:
	@$(DOTFILES)/bin/setup-ubuntu $(ARGS)

setup-macos:
	@$(DOTFILES)/bin/setup-macos $(ARGS)

setup-neovim: bin
	@echo "Installing/updating Neovim..."
	@$(DOTFILES)/bin/setup-neovim $(ARGS)

setup-clojure-lsp: bin
	@echo "Installing/updating clojure-lsp..."
	@$(DOTFILES)/bin/setup-clojure-lsp $(ARGS)

setup-neil: bin
	@echo "Installing/updating neil..."
	@$(DOTFILES)/bin/setup-neil $(ARGS)

# --- Utilities ---

# Print a Make variable, for example `make print-DOTFILES`.
print-%:
	@echo '$* = $($*)'
