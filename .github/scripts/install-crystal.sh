#!/usr/bin/env bash
# Install the pinned Crystal toolchain on a Linux x86_64 GitHub runner.
# The version and the checksum are written here and nowhere else in CI.
set -euo pipefail

version=1.22.3
sha256=140302ecb6316b6202895caf3a4764810a0d60b0ca2d81c8156891171dc2ff60

archive="crystal-${version}-1-linux-x86_64-bundled.tar.gz"
scratch=$(mktemp -d "${RUNNER_TEMP:?}/crystal.XXXXXX")
curl --fail --silent --show-error --location --retry 3 \
  "https://github.com/crystal-lang/crystal/releases/download/${version}/${archive}" \
  -o "$scratch/$archive"
printf '%s  %s\n' "$sha256" "$scratch/$archive" | sha256sum --check --strict
mkdir "$scratch/install"
tar -xzf "$scratch/$archive" -C "$scratch/install" --strip-components=2
rm "$scratch/$archive"
"$scratch/install/bin/crystal" --version | tee "$scratch/version"
grep -qF "Crystal $version " "$scratch/version"
printf '%s\n' "$scratch/install/bin" >> "${GITHUB_PATH:?}"
