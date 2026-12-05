#!/bin/sh
# Packs release executables into archives with the layout of AIHC's own:
# aihc-VERSION-TARGET/aihc and LICENSE, in aihc-VERSION-TARGET.tar.gz, with
# their checksums in SHA256SUMS.
#
#   scripts/package-release.sh --out DIR TARGET=EXECUTABLE...
#
# The archives depend only on the executables: every entry has the owner
# 0:0, the time 1970-01-01, and a mode of 755 or 644, the entries are in
# order of name, and gzip stores no name or time.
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
staging=$(mktemp -d "$out/staging.XXXXXX")
trap 'rm -rf "$staging"' EXIT

archives=
for pair in "$@"; do
  target=${pair%%=*}
  executable=${pair#*=}
  name=aihc-$version-$target
  mkdir "$staging/$name"
  cp "$executable" "$staging/$name/aihc"
  cp vendor/aihc/LICENSE "$staging/$name/LICENSE"
  chmod 755 "$staging/$name" "$staging/$name/aihc"
  chmod 644 "$staging/$name/LICENSE"
  tar --create --directory "$staging" --format=ustar --sort=name \
    --owner=0 --group=0 --numeric-owner --mtime=@0 "$name" |
    gzip -9 -n >"$out/$name.tar.gz"
  archives="$archives $name.tar.gz"
done

# shellcheck disable=SC2086 # the names have no spaces
(cd "$out" && sha256sum $archives | sort -k 2 >SHA256SUMS)
cat "$out/SHA256SUMS"
