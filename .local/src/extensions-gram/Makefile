MAKEFLAGS += --always-make

RUNNER := podman

REGISTRY := ghcr.io/bkhl/dotfiles
ARTIFACT := $(REGISTRY)/extensions-gram:latest
ARTIFACT_TYPE := application/vnd.bkhl.gram-extensions.v1

DIST := ../dist/extensions-gram

CACHE := $(REGISTRY)/extensions-gram-cache
PUSH_CACHE :=

help:
	make --print-targets

build:
	rm -rf $(DIST)
	mkdir -p $(DIST)
	$(RUNNER) build --file Containerfile \
		--cache-from $(CACHE) $(if $(PUSH_CACHE),--cache-to $(CACHE)) \
		--output type=local,dest=$(DIST) .
	../../libexec/package-artifact.sh $(DIST)

push:
	$(RUNNER) artifact add --replace --type $(ARTIFACT_TYPE) $(ARTIFACT) $(DIST)/*.tar.gz $(DIST)/*.sha256
	$(RUNNER) artifact push $(ARTIFACT)
