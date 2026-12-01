#!/usr/bin/env python3

"""
Turn the home directory into a checkout of this repository.

Only intended to be run through the Makefile, in a checkout outside of the home
directory. Nothing in the home directory is changed before confirmation,
except that ~/.git is created.
"""

import os
import shutil
import subprocess
import sys
from pathlib import Path
from textwrap import dedent

HOME = Path.home().resolve()


def git(*arguments):
    result = subprocess.run(["git", "-C", HOME, *arguments], stdout=subprocess.PIPE)
    if result.returncode:
        sys.exit(f"Failed: git {' '.join(map(str, arguments))}")
    return os.fsdecode(result.stdout).rstrip("\n")


def is_directory(path):
    return path.is_dir() and not path.is_symlink()


def find_replaced(path):
    """
    Find what checking out a path would replace.
    """
    for parent in reversed(path.parents):
        if os.path.lexists(parent) and not is_directory(parent):
            return parent

    return path if os.path.lexists(path) else None


def format_overwrite_entry(path):
    name = path.relative_to(HOME)
    if path.is_symlink():
        return f"{name} -> {path.readlink()}"
    return f"{name}/" if path.is_dir() else str(name)


def main():
    # These could make git use a different repository, index or configuration.
    for variable in git("rev-parse", "--local-env-vars").split():
        os.environ.pop(variable, None)

    if os.path.lexists(HOME / ".git"):
        sys.exit(f"{HOME}/.git already exists.")

    url = git("-C", Path(__file__).resolve().parent, "config", "remote.origin.url")

    try:
        git("init", "--quiet")
        git("remote", "add", "origin", url)
        git("config", "status.showUntrackedFiles", "no")

        git("fetch", "--quiet", "--no-auto-maintenance", "origin")
        git("read-tree", "origin/main")

        changed = git("diff", "--name-only", "-z")
        replaced = {find_replaced(HOME / p) for p in changed.split("\0") if p} - {None}

        lines = [f"    {format_overwrite_entry(path)}" for path in sorted(replaced)]
        print(
            dedent(
                """
                Deploying {commit}
                from {url} to {home}

                Will be overwritten or deleted:
                {replaced}
                """
            ).format(
                commit=git("log", "-1", "--format=%h %s (%cs)", "origin/main"),
                url=url,
                home=HOME,
                replaced="\n".join(lines) or "    (nothing)",
            )
        )

        try:
            answer = input("Type “overwrite” to continue: ")
        except (EOFError, KeyboardInterrupt):
            answer = None
        if answer != "overwrite":
            sys.exit("\nAborted..")

        git("checkout", "--quiet", "--force", "-B", "main", "--track", "origin/main")
    except BaseException:
        shutil.rmtree(HOME / ".git", ignore_errors=True)
        raise

    print(f"\nDone. Run “make install” in {HOME} to install fonts.")


if __name__ == "__main__":
    main()
