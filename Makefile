MAKEFLAGS += --always-make

all:
	make --print-targets

bootstrap:
	"$(CURDIR)/.local/libexec/bootstrap.py"

gnome-config:
	$(MAKE) -C .local/src/gnome-config

install: artifacts artifact-check-timer gnome-config

artifacts:
	"$(CURDIR)/.local/libexec/install-artifacts.py" install

artifact-check-timer:
	systemctl --user daemon-reload
	systemctl --user enable --now check-artifacts.timer

backup-timer:
	systemctl --user daemon-reload
	systemctl --user enable --now backup.timer

check notify:
	"$(CURDIR)/.local/libexec/install-artifacts.py" $@

prune:
	podman image prune --force
	buildah rm --all
	rm -rf .local/share/containers/storage/artifacts .cache/gnome-software .cache/libdnf5
