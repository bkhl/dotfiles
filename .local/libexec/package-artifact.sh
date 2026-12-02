#!/bin/bash

# Package each <dist>/<name> as <dist>/<name>.tar.gz, with a file list in
# <dist>/<name>.sha256.

set -o errexit -o nounset -o pipefail

export LC_ALL=C

dist=$1

for directory in "${dist}"/*/; do
    name="$(basename "${directory}")"

    find "${directory}" -type f -printf '%P\0' \
        | sort --zero-terminated \
        | env --chdir="${directory}" xargs --null --no-run-if-empty sha256sum \
        > "${dist}/${name}.sha256"

    # Flags based on https://www.gnu.org/software/tar/manual/html_node/Reproducibility.html
    # to ensure the artifact doesn't change if rebuilt with the same content.
    tar --create \
        --directory "${directory}" \
        --sort=name \
        --mtime=@0 \
        --owner=0 \
        --group=0 \
        --numeric-owner \
        --format=posix \
        --pax-option=exthdr.name=%d/PaxHeaders/%f,delete=atime,delete=ctime \
        . \
        | gzip --best --no-name > "${dist}/${name}.tar.gz"
done
