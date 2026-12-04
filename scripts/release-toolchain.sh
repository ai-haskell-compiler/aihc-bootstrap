#!/bin/sh
# Builds the toolchain of nix/release-toolchain.nix for a target and prints
# the shell file to source, which stays as build/toolchain/TARGET.sh (a
# root for Nix's garbage collector).
#
# usage: scripts/release-toolchain.sh apple-arm64|linux-amd64
#
#   . "$(scripts/release-toolchain.sh linux-amd64)"
set -eu

target=${1:?usage: scripts/release-toolchain.sh apple-arm64|linux-amd64}
case "$target" in
apple-arm64 | linux-amd64) ;;
*)
	echo "unknown target: $target" >&2
	exit 2
	;;
esac

here=$(cd "$(dirname "$0")/.." && pwd)
mkdir -p "$here/build/toolchain"
nix-build "$here" -A "release-env.$target" -o "$here/build/toolchain/$target.sh" >&2
echo "$here/build/toolchain/$target.sh"
