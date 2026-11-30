MAKEFLAGS += --always-make

RUNNER := podman

REGISTRY := ghcr.io/bkhl/dotfiles
ARTIFACT := $(REGISTRY)/font-inter:latest

DIST := ../dist/font-inter

help:
	make --print-targets

build:
	rm -rf $(DIST)
	mkdir -p $(DIST)
	$(RUNNER) build --file Containerfile --output type=local,dest=$(DIST) .

push:
	$(RUNNER) artifact add --replace $(ARTIFACT) $(DIST)/*
	$(RUNNER) artifact push $(ARTIFACT)
