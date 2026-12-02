MAKEFLAGS += --always-make

.NOTPARALLEL:

RUNNER := podman

REGISTRY := ghcr.io/bkhl/dotfiles
ARTIFACT := $(REGISTRY)/font-synkronisius:latest
ARTIFACT_TYPE := application/vnd.bkhl.font.v1

DIST := ../dist/font-synkronisius

FAMILIES := sans-normal sans-fixed serif-normal serif-fixed

help:
	make --print-targets

build: clean $(FAMILIES:%=build-%)
	../../libexec/package-artifact.sh $(DIST)

clean:
	rm -rf $(DIST)

$(FAMILIES:%=build-%): build-%:
	mkdir -p $(DIST)
	$(RUNNER) build --file Containerfile --build-arg FAMILY=$* --output type=local,dest=$(DIST) .

push:
	$(RUNNER) artifact add --replace --type $(ARTIFACT_TYPE) $(ARTIFACT) $(DIST)/*.tar.gz $(DIST)/*.sha256
	$(RUNNER) artifact push $(ARTIFACT)
