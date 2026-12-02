MAKEFLAGS += --always-make

RUNNER := podman

REGISTRY := ghcr.io/bkhl/dotfiles
ARTIFACT := $(REGISTRY)/font-charis:latest
ARTIFACT_TYPE := application/vnd.bkhl.font.v1

DIST := ../dist/font-charis

help:
	make --print-targets

build:
	rm -rf $(DIST)
	mkdir -p $(DIST)
	$(RUNNER) build --file Containerfile --output type=local,dest=$(DIST) .
	../../libexec/package-artifact.sh $(DIST)

push:
	$(RUNNER) artifact add --replace --type $(ARTIFACT_TYPE) $(ARTIFACT) $(DIST)/*.tar.gz $(DIST)/*.sha256
	$(RUNNER) artifact push $(ARTIFACT)
