#!/bin/sh
# Runs muschel's test namespaces that pass on Jolt (test-jolt/jolt_runner.clj).
# Set JOLT to a Jolt executable to skip the download.
set -eu
cd "$(dirname "$0")"
if [ -z "${JOLT:-}" ]; then
  out=$(mktemp -d)
  trap 'rm -rf "$out"' EXIT
  archive=jolt-v0.8.35-x86_64-linux.tar.gz
  (cd "$out"
   curl -fsSL --retry 3 -O "https://github.com/jolt-lang/jolt/releases/download/v0.8.35/$archive"
   echo "774b9df94720c9949cd8c3a4587c620b8d18098df4c29ff9a61dbb41f49e620f  $archive" | sha256sum -c -
   tar -xzf "$archive")
  JOLT="$out/${archive%.tar.gz}/jolt"
fi
"$JOLT" -Srepro -M:test
