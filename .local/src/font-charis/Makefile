MAKEFLAGS += --always-make

RUNNER := podman

REGISTRY := ghcr.io/bkhl/dotfiles
ARTIFACT := $(REGISTRY)/font-charis:latest

DIST := ../dist/font-charis

help:
	make --print-targets

build:
	rm -rf $(DIST)
	mkdir -p $(DIST)
	$(RUNNER) build --file Containerfile --output type=local,dest=$(DIST) .

push:
	$(RUNNER) artifact add --replace $(ARTIFACT) $(DIST)/*
	$(RUNNER) artifact push $(ARTIFACT)
