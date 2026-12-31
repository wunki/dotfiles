# macOS settings applied by `setup-macos`. Sourced by bin/setup-macos, which
# defines `pref`:
#
#   pref <domain> <key> <type> <value>
#
# <domain> is a `defaults` domain; -g is the global domain (NSGlobalDomain).
# <type> is bool, int, float, string, or empty-array. `pref` only writes a
# value that differs, so rerunning is cheap. `setup-macos --check` lists the
# values that differ without changing them.
#
# Active lines apply to every Mac that runs setup-macos, and replace what is
# set there, such as the pinned Dock apps. Commented lines are suggestions:
# uncomment the ones you want.

# --- Keyboard ---------------------------------------------------------------
# Faster than System Settings allows (its minimums are 2 and 15).
# KeyRepeat is in units of 15 ms; InitialKeyRepeat too. Log out to apply.
pref -g KeyRepeat int 1
pref -g InitialKeyRepeat int 12
# Repeat keys on hold instead of showing the accent picker.
# pref -g ApplePressAndHoldEnabled bool false
# Tab moves focus between all controls in dialogs.
# pref -g AppleKeyboardUIMode int 3
# Globe/fn key: 0 nothing, 1 change input source, 2 emoji, 3 dictation.
# pref com.apple.HIToolbox AppleFnUsageType int 0

# --- Text input -------------------------------------------------------------
# pref -g NSAutomaticSpellingCorrectionEnabled bool false
# pref -g NSAutomaticCapitalizationEnabled bool false
# pref -g NSAutomaticPeriodSubstitutionEnabled bool false
# pref -g NSAutomaticQuoteSubstitutionEnabled bool false
# pref -g NSAutomaticDashSubstitutionEnabled bool false

# --- Appearance -------------------------------------------------------------
pref -g AppleInterfaceStyle string Dark
# pref -g AppleShowScrollBars string Always
# Save new documents to disk instead of iCloud by default.
# pref -g NSDocumentSaveNewDocumentsToCloud bool false

# --- Animations -------------------------------------------------------------
# Undocumented keys that shorten or skip system animations. Apple may ignore
# them in a later release; undo one with `defaults delete <domain> <key>`.
# Space switching has no key: turn on Reduce Motion in System Settings >
# Accessibility > Motion, which `defaults` cannot write without Full Disk
# Access.
# No zoom when windows open and close.
pref -g NSAutomaticWindowAnimationsEnabled bool false
# Sheets and zoom-resize finish at once (the default is 0.2 seconds).
pref -g NSWindowResizeTime float 0.001
# Faster Mission Control.
pref com.apple.dock expose-animation-duration float 0.1
# No bounce in the Dock while an app launches.
pref com.apple.dock launchanim bool false
# Scale is quicker than the default genie effect when minimizing.
pref com.apple.dock mineffect string scale

# --- Dock -------------------------------------------------------------------
pref com.apple.dock autohide bool true
pref com.apple.dock tilesize int 48
# No pinned apps; the Dock only shows running apps.
pref com.apple.dock persistent-apps empty-array
# pref com.apple.dock autohide-delay float 0
# pref com.apple.dock autohide-time-modifier float 0.3
# pref com.apple.dock show-recents bool false
# Keep Spaces in a fixed order instead of sorting by recent use.
# pref com.apple.dock mru-spaces bool false
# pref com.apple.dock minimize-to-application bool true

# --- Window management ------------------------------------------------------
# No gaps between tiled windows.
pref com.apple.WindowManager EnableTiledWindowMargins bool false
# Only show the desktop on wallpaper click in Stage Manager.
# pref com.apple.WindowManager EnableStandardClickToShowDesktop bool false

# --- Finder -----------------------------------------------------------------
pref -g AppleShowAllExtensions bool true
# Column view; new windows open the home folder.
pref com.apple.finder FXPreferredViewStyle string clmv
pref com.apple.finder NewWindowTarget string PfHm
# pref com.apple.finder ShowPathbar bool true
# pref com.apple.finder ShowStatusBar bool true
# pref com.apple.finder AppleShowAllFiles bool true
# pref com.apple.finder _FXSortFoldersFirst bool true
# Search the current folder by default.
# pref com.apple.finder FXDefaultSearchScope string SCcf
# pref com.apple.finder FXEnableExtensionChangeWarning bool false
# No .DS_Store files on network and USB volumes.
# pref com.apple.desktopservices DSDontWriteNetworkStores bool true
# pref com.apple.desktopservices DSDontWriteUSBStores bool true

# --- Trackpad ---------------------------------------------------------------
# Tap to click (built-in and Bluetooth trackpads).
# pref com.apple.AppleMultitouchTrackpad Clicking bool true
# pref com.apple.driver.AppleBluetoothMultitouch.trackpad Clicking bool true
# pref com.apple.AppleMultitouchTrackpad TrackpadThreeFingerDrag bool true
# pref com.apple.driver.AppleBluetoothMultitouch.trackpad TrackpadThreeFingerDrag bool true

# --- Screenshots ------------------------------------------------------------
# pref com.apple.screencapture disable-shadow bool true
# pref com.apple.screencapture type string png
