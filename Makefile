MAKEFLAGS += --always-make

all:
	make --print-targets

bootstrap:
	"$(CURDIR)/.local/libexec/bootstrap.py"

desktop_config:
	$(MAKE) -C .local/src/desktop_config

install:
	"$(CURDIR)/.local/libexec/install-artifacts.py" $@
	systemctl --user daemon-reload
	systemctl --user enable --now check-artifacts.timer

check notify:
	"$(CURDIR)/.local/libexec/install-artifacts.py" $@
