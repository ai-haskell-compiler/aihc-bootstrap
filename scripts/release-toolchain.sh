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
# The nixpkgs of the commit of AIHC that the bootstrap builds.
aihc="git+file://$here/vendor/aihc?rev=$(git -C "$here/vendor/aihc" rev-parse HEAD)"
mkdir -p "$here/build/toolchain"
nix build --impure --out-link "$here/build/toolchain/$target.sh" \
	--expr "(import $here/nix/release-toolchain.nix { aihc = \"$aihc\"; }).$target" >&2
echo "$here/build/toolchain/$target.sh"
