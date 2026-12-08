#!/bin/sh
# Compresses release executables as AIHC's own releases do: each one is
# aihc-VERSION-TARGET.gz, the executable compressed with gzip and not a tar
# archive, with their checksums in SHA256SUMS.
#
#   scripts/package-release.sh --out DIR [--hsc2hs TARGET=DIR]... TARGET=EXECUTABLE...
#
# Each --hsc2hs gives a directory of hsc2hs for a target, with bin/hsc2hs
# and lib/template-hsc.h (scripts/release-builds.sh). It becomes
# hsc2hs-VERSION-TARGET.tar.gz, with the files in hsc2hs-VERSION-TARGET/.
#
# The files depend only on their contents: gzip stores no name or time, and
# the tar archives have fixed times, owners and modes.
set -eu

hsc2hs_version=0.68.10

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
  echo "usage: $0 --out DIR [--hsc2hs TARGET=DIR]... TARGET=EXECUTABLE..." >&2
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

for pair in $hsc2hs; do
  target=${pair%%=*}
  directory=${pair#*=}
  base=hsc2hs-$hsc2hs_version-$target
  name=$base.tar.gz
  staging=$(mktemp -d)
  mkdir -p "$staging/$base/bin" "$staging/$base/lib"
  cp "$directory/bin/hsc2hs" "$staging/$base/bin/hsc2hs"
  cp "$directory/lib/template-hsc.h" "$staging/$base/lib/template-hsc.h"
  chmod 755 "$staging/$base" "$staging/$base/bin" "$staging/$base/lib" "$staging/$base/bin/hsc2hs"
  chmod 644 "$staging/$base/lib/template-hsc.h"
  tar -C "$staging" --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner \
    --format=ustar -cf - "$base" | gzip -9 -n >"$out/$name"
  rm -rf "$staging"
  files="$files $name"
done

# shellcheck disable=SC2086 # the names have no spaces
(cd "$out" && sha256sum $files | sort -k 2 >SHA256SUMS)
cat "$out/SHA256SUMS"
