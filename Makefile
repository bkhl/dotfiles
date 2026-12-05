MAKEFLAGS += --always-make

all:
	make --print-targets

bootstrap:
	"$(CURDIR)/.local/libexec/bootstrap.py"

desktop_config:
	$(MAKE) -C .local/src/desktop_config

install: artifacts artifact_check_timer desktop_config

artifacts:
	"$(CURDIR)/.local/libexec/install-artifacts.py" install

artifact_check_timer:
	systemctl --user daemon-reload
	systemctl --user enable --now check-artifacts.timer

backup_timer:
	systemctl --user daemon-reload
	systemctl --user enable --now backup.timer

check notify:
	"$(CURDIR)/.local/libexec/install-artifacts.py" $@

prune:
	podman image prune --force
	buildah rm --all
	podman artifact rm --all
	rm -rf .cache/gnome-software .cache/libdnf5
