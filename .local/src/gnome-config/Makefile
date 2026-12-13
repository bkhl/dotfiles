MAKEFLAGS += --always-make

MONOSPACE_FONT := Synkronisius Sans Fixed 13

INPUT_SOURCES := [('xkb', 'us+altgr-intl'), ('xkb', 'th')]

PTYXIS_PROFILE_UUID := 6e19c4123a4ab6cfe8e583ee68e7f81d

all: config

config:
	# Fonts
	dconf write /org/gnome/desktop/interface/monospace-font-name "'$(MONOSPACE_FONT)'"

	# High contrast mode
	dconf write /org/gnome/desktop/a11y/interface/high-contrast true

	# Accent colour
	dconf write /org/gnome/desktop/interface/accent-color "'teal'"

	# Desktop background
	dconf write /org/gnome/desktop/background/picture-options "'stretched'"
	dconf write /org/gnome/desktop/background/picture-uri "'file://$(HOME)/.local/share/backgrounds/teal-light.svg'"
	dconf write /org/gnome/desktop/background/picture-uri-dark "'file://$(HOME)/.local/share/backgrounds/teal-dark.svg'"

	# Clock
	dconf write /org/gnome/desktop/interface/clock-format "'24h'"
	dconf write /org/gnome/desktop/interface/clock-show-weekday true

	# Disable event sounds
	dconf write /org/gnome/desktop/sound/event-sounds false

	# Night Light
	dconf write /org/gnome/settings-daemon/plugins/color/night-light-enabled true
	dconf write /org/gnome/settings-daemon/plugins/color/night-light-schedule-automatic true
	dconf write /org/gnome/settings-daemon/plugins/color/night-light-temperature 'uint32 3700'

	# Do not suspend when on AC power
	dconf write /org/gnome/settings-daemon/plugins/power/sleep-inactive-ac-type "'nothing'"

	# Disable automatic problem reporting by ABRT
	dconf write /org/gnome/desktop/privacy/report-technical-problems false

	# File chooser
	dconf write /org/gtk/settings/file-chooser/clock-format "'24h'"
	dconf write /org/gtk/settings/file-chooser/sort-directories-first false
	dconf write /org/gtk/gtk4/settings/file-chooser/sort-directories-first false

	# Nautilus file manager
	dconf write /org/gnome/nautilus/preferences/default-folder-viewer "'list-view'"
	dconf write /org/gnome/nautilus/preferences/search-filter-time-type "'last_modified'"

	# Ptyxis terminal emulator
	dconf write /org/gnome/Ptyxis/restore-session false
	dconf write /org/gnome/Ptyxis/restore-window-size false
	dconf write /org/gnome/Ptyxis/audible-bell false
	dconf write /org/gnome/Ptyxis/enable-a11y false
	dconf write /org/gnome/Ptyxis/interface-style "'system'"
	dconf write /org/gnome/Ptyxis/profile-uuids "['$(PTYXIS_PROFILE_UUID)']"
	dconf write /org/gnome/Ptyxis/default-profile-uuid "'$(PTYXIS_PROFILE_UUID)'"
	dconf write /org/gnome/Ptyxis/Profiles/$(PTYXIS_PROFILE_UUID)/palette "'gnome-high-contrast'"
	dconf write /org/gnome/Ptyxis/Profiles/$(PTYXIS_PROFILE_UUID)/limit-scrollback false

	# Disable activity hot corner
	dconf write /org/gnome/desktop/interface/enable-hot-corners false

	# Add some menu bar buttons
	dconf write /org/gnome/desktop/wm/preferences/button-layout "'appmenu:minimize,maximize,close'"

	# Keyboard settings
	dconf write /org/gnome/desktop/input-sources/sources "$(INPUT_SOURCES)"
	dconf write /org/gnome/desktop/input-sources/mru-sources "$(INPUT_SOURCES)"
	dconf write /org/gnome/desktop/input-sources/per-window false
	dconf write /org/gnome/desktop/input-sources/xkb-options "['lv3:ralt_switch', 'compose:caps']"

	# Make app switcher cycle between windows in the current workspace only
	dconf write /org/gnome/shell/app-switcher/current-workspace-only true
