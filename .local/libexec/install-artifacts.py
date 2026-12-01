#!/usr/bin/env python3

"""
Install files published as OCI artifacts in the home directory.

Only intended to be run through the Makefile in the home directory.

Each artifact is a flat set of files, that replaces one directory.
"""

import hashlib
import json
import shutil
import subprocess
import sys
from pathlib import Path

REGISTRY = "ghcr.io/bkhl/dotfiles"

FONTS = Path.home() / ".local/share/fonts"

DIRECTORIES = {
    "font-charis": FONTS / "Charis",
    "font-inter": FONTS / "Inter",
    "font-synkronisius": FONTS / "Synkronisius",
}

DIGEST_FILE = ".digest"


def run(*command):
    return subprocess.run(command, check=True, stdout=subprocess.PIPE).stdout


def installed_digest(directory):
    path = directory / DIGEST_FILE
    return path.read_text().strip() if path.exists() else None


def sha256(data):
    return "sha256:" + hashlib.sha256(data).hexdigest()


def remote_digests(name):
    manifest = run("skopeo", "inspect", "--raw", f"docker://{REGISTRY}/{name}:latest")

    # Podman records the creation time in the manifest, so publishing the same files
    # again changes its digest. Compare only file names and contents instead.
    files = sorted(
        (layer["annotations"]["org.opencontainers.image.title"], layer["digest"])
        for layer in json.loads(manifest)["layers"]
    )

    return sha256(manifest), sha256(json.dumps(files).encode())


def install(name, directory, manifest_digest, files_digest):
    reference = f"{REGISTRY}/{name}@{manifest_digest}"

    run("podman", "artifact", "pull", "--quiet", reference)
    try:
        if directory.exists():
            shutil.rmtree(directory)
        directory.mkdir(parents=True)
        run("podman", "artifact", "extract", reference, directory)
        (directory / DIGEST_FILE).write_text(f"{files_digest}\n")
    finally:
        run("podman", "artifact", "rm", reference)

    print(f"{name}: installed in {directory}")


def main():
    _, subcommand = sys.argv
    outdated = []
    failed = []

    for name, directory in DIRECTORIES.items():
        try:
            manifest_digest, files_digest = remote_digests(name)
        except subprocess.CalledProcessError:
            if subcommand != "notify":
                raise
            print(f"{name}: check failed")
            failed.append(name)
            continue

        if files_digest == installed_digest(directory):
            print(f"{name}: up to date")
        elif subcommand == "install":
            install(name, directory, manifest_digest, files_digest)
        else:
            print(f"{name}: outdated")
            outdated.append(name)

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
