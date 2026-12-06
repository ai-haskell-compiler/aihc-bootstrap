#!/bin/sh
# Compresses release executables as AIHC's own releases do: each one is
# aihc-VERSION-TARGET.gz, the executable compressed with gzip and not a tar
# archive, with their checksums in SHA256SUMS.
#
#   scripts/package-release.sh --out DIR TARGET=EXECUTABLE...
#
# The files depend only on the executables: gzip stores no name or time.
set -eu

out=
while [ $# -gt 0 ]; do
  case "$1" in
  --out)
    out=$2
    shift 2
    ;;
  *) break ;;
  esac
done
if [ -z "$out" ] || [ $# -eq 0 ]; then
  echo "usage: $0 --out DIR TARGET=EXECUTABLE..." >&2
  exit 1
fi

version=$(sed -n 's/^version: *//p' vendor/aihc/bin/aihc/aihc.cabal)
mkdir -p "$out"

files=
for pair in "$@"; do
  target=${pair%%=*}
  executable=${pair#*=}
  name=aihc-$version-$target.gz
  gzip -9 -n -c "$executable" >"$out/$name"
  files="$files $name"
done

# shellcheck disable=SC2086 # the names have no spaces
(cd "$out" && sha256sum $files | sort -k 2 >SHA256SUMS)
cat "$out/SHA256SUMS"
