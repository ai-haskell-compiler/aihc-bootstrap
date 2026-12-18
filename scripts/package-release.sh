#!/bin/sh
# Compresses release executables as AIHC's own releases do: each one is
# aihc-VERSION-TARGET.gz, the executable compressed with gzip and not a tar
# archive, with their checksums in SHA256SUMS.
#
#   scripts/package-release.sh --out DIR [--hsc2hs TARGET=DIRECTORY]... TARGET=EXECUTABLE...
#
# Each --hsc2hs names a directory of hsc2hs that scripts/release-builds.sh
# lays out (hsc2hs-TARGET: bin, libexec and share). hsc2hs needs its
# template, so it is a tar archive, hsc2hs-0.68.10-TARGET.tar.gz, whose
# files are in the directory hsc2hs-0.68.10-TARGET.
#
# The files depend only on the executables: gzip stores no name or time,
# and GNU tar is told to store no time, owner or order of its own.
set -eu

# The hsc2hs of the bootstrap (scripts/fetch-sources.py).
hsc2hs_release="hsc2hs-0.68.10"

out=
hsc2hs=
while [ $# -gt 0 ]; do
  case "$1" in
  --out)
    out=$2
    shift 2
    ;;
  --hsc2hs)
    hsc2hs="$hsc2hs $2"
    shift 2
    ;;
  *) break ;;
  esac
done
if [ -z "$out" ] || [ $# -eq 0 ]; then
  echo "usage: $0 --out DIR [--hsc2hs TARGET=DIRECTORY]... TARGET=EXECUTABLE..." >&2
  exit 1
fi

version=$(sed -n 's/^version: *//p' vendor/aihc/bin/aihc/aihc.cabal)
mkdir -p "$out"
out=$(cd "$out" && pwd)

files=
for pair in "$@"; do
  target=${pair%%=*}
  executable=${pair#*=}
  name=aihc-$version-$target.gz
  gzip -9 -n -c "$executable" >"$out/$name"
  files="$files $name"
done

for pair in $hsc2hs; do
  target=${pair%%=*}
  directory=${pair#*=}
  name=$hsc2hs_release-$target.tar.gz
  tar --create --format=ustar --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner \
    --mode='u+rwX,go+rX,go-w' --directory="$directory" --transform="s|^\.|$hsc2hs_release-$target|" . |
    gzip -9 -n >"$out/$name"
  files="$files $name"
done

# shellcheck disable=SC2086 # the names have no spaces
(cd "$out" && sha256sum $files | sort -k 2 >SHA256SUMS)
cat "$out/SHA256SUMS"
