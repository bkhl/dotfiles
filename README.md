# Configuration files

## Installation

Clone this repository, and deploy it to `$HOME`:

```sh
git clone 'git@github.com:bkhl/dotfiles.git' ~/Workspace/dotfiles
make -C ~/Workspace/dotfiles bootstrap
```

This makes `$HOME` a checkout of `main`, with untracked files hidden in `git status`. _Will overwrite files in home directory if needed_, after listing them and asking for confirmation.

Install or update artifacts (see below), enable a systemd timer that checks and
notifies on updates, and set some GNOME settings:

```sh
make -C ~ install
```

Only install/update artifacts:

```sh
make -C ~ artifacts
```

Check if there are updates:

```sh
make -C ~ check
```

Free disk space, by removing unused Podman data and some caches:

```sh
make -C ~ prune
```

## Artifacts

GitHub Action workflows build these in containers, and publish them as OCI
artifacts to GHCR:

- `font-*`: fonts, for `~/.local/share/fonts`.
- `extensions-gram`: Gram extensions, compiled as Gram would, for
  `~/.local/share/gram/extensions/installed`.

Each OCI artifact contains a `<name>.tar.gz` and `<name>.sha256` which can be
used to determine if the files need to be replaced.
