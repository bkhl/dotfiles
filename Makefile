MAKEFLAGS += --always-make

all:
	make --print-targets

desktop_config:
	$(MAKE) -C .local/src/desktop_config

install:
	$(CURDIR)/.local/libexec/install-artifacts.py $@
	systemctl --user daemon-reload
	systemctl --user enable --now check-artifacts.timer

check notify:
	$(CURDIR)/.local/libexec/install-artifacts.py $@
