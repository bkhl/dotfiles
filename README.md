# Configuration files

## Installation

Clone this repository, and deploy it to `$HOME`:

```sh
git clone 'git@github.com:bkhl/dotfiles.git' ~/Workspace/dotfiles
make -C ~/Workspace/dotfiles bootstrap
```

This makes `$HOME` a checkout of `main`, with untracked files hidden in `git status`. _Will overwrite files in home directory if needed_, after listing them and asking for confirmation.

## Fonts

The fonts are built in containers, and there are GitHub Action workflows that publish them as OCI artifacts to GHCR.

Install/update fonts, enable a timer that notifies when there are updates, and set some GNOME settings:

```sh
make -C ~ install
```

Only install/update fonts:

```sh
make -C ~ artifacts
```

Check if there are updates:

```sh
make -C ~ check
```
