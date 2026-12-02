#!/usr/bin/env python3

"""
Install files published as OCI artifacts in the home directory.

Only intended to be run through the Makefile in the home directory.

Each artifact holds pairs of <name>.tar.gz and <name>.sha256. The archive is
unpacked into the directory <name> if the directory is missing, or if its contents
doesn't match the <name>.sha256 file.
"""

import hashlib
import shutil
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path

REGISTRY = "ghcr.io/bkhl/dotfiles"

FONTS = Path.home() / ".local/share/fonts"

DIRECTORIES = {
    "font-charis": FONTS,
    "font-inter": FONTS,
    "font-synkronisius": FONTS,
    "extensions-gram": Path.home() / ".local/share/gram/extensions/installed",
}


def run(*command):
    return subprocess.run(command, check=True, stdout=subprocess.PIPE).stdout


def installed_files(directory):
    files = {}
    for path in directory.rglob("*"):
        if path.is_file():
            name = path.relative_to(directory).as_posix()
            files[name] = hashlib.sha256(path.read_bytes()).hexdigest()
    return files


def listed_files(path):
    return {
        name: digest
        for digest, name in (line.split("  ", 1) for line in path.read_text().splitlines())
    }


def no_mtime(member, path):
    """
    In the archives all the files have mtime 0, to allow for reproducible builds.
    This works badly with Fontconfig caching, so filter out the mtime here so that
    the unpacked files get the current time as their mtime.
    """
    return tarfile.data_filter(member, path).replace(mtime=None)


def install(archive, target):
    if target.exists():
        shutil.rmtree(target)
    target.mkdir(parents=True)
    with tarfile.open(archive) as tar:
        tar.extractall(target, filter=no_mtime)


def main():
    _, subcommand = sys.argv
    outdated = []
    failed = []

    for artifact, directory in DIRECTORIES.items():
        reference = f"{REGISTRY}/{artifact}:latest"

        try:
            run("podman", "artifact", "pull", "--quiet", reference)

            with tempfile.TemporaryDirectory() as temporary:
                temporary = Path(temporary)
                run("podman", "artifact", "extract", reference, temporary)

                archives = {
                    path.name.removesuffix(".tar.gz")
                    for path in temporary.glob("*.tar.gz")
                }
                lists = {path.stem for path in temporary.glob("*.sha256")}
                if not archives or archives != lists:
                    raise RuntimeError(
                        f"expected matching .tar.gz and .sha256 files in {reference}"
                    )

                names = [
                    name
                    for name in sorted(archives)
                    if listed_files(temporary / f"{name}.sha256")
                    != installed_files(directory / name)
                ]

                if not names:
                    print(f"{artifact}: up to date")
                elif subcommand == "install":
                    for name in names:
                        install(temporary / f"{name}.tar.gz", directory / name)
                        print(f"{artifact}: installed {name} into {directory / name}")
                else:
                    print(f"{artifact}: outdated: {', '.join(names)}")
                    outdated.append(artifact)
        except Exception:
            if subcommand != "notify":
                raise
            print(f"{artifact}: check failed")
            failed.append(artifact)

    if subcommand == "notify" and outdated:
        lines = outdated + [f"{name} (check failed)" for name in failed]
        run(
            "notify-send",
            "--app-name=Artifact updates",
            "Updates available, run “make install”",
            "\n".join(lines),
        )
    elif failed:
        sys.exit(1)


if __name__ == "__main__":
    try:
        main()
    except subprocess.CalledProcessError as error:
        sys.exit(f"Failed: {' '.join(map(str, error.cmd))}")
    except RuntimeError as error:
        sys.exit(f"Failed: {error}")
