#!/bin/sh
# Runs AIHC in the interpreter. The arguments are AIHC's own command line.
# AIHC_BOOTSTRAP_FLAGS=--survey reports what is unsupported instead of running.
# AIHC_INTERPRETER is the interpreter's executable, which the flake builds
# (nix run .#run-aihc and the other apps set it).
#
# The source directories are those of the aihc library and its first-party
# dependencies, with the hackage and pretty-ui flags off. A directory after
# +OverloadedStrings has that extension on, as the package's .cabal file
# says. AIHC and its three libraries are the submodules in vendor/, pinned
# to one commit each; set AIHC to use another
# checkout, with aihc-parser, aihc-cpp and aihc-cabal-syntax beside it.
#
# AIHC looks for its core libraries in core-libs/ of the directory it is
# started in, and rewrites that directory's aihc.lock if there is one. So
# it is started in a directory of its own, build/aihc-work, where core-libs
# is a link to AIHC's. A file on the command line has to be given with its
# whole path.
set -eu

here=$(cd "$(dirname "$0")/.." && pwd)
aihc=$(cd "${AIHC:-$here/vendor/aihc}" && pwd)
mkdir -p "$here/build/aihc-work"
# Not made again if it is there: of two AIHCs that start together, one
# would find the other's link in its way.
if [ "$(readlink "$here/build/aihc-work/core-libs" || true)" != "$aihc/core-libs" ]; then
    ln -sfn "$aihc/core-libs" "$here/build/aihc-work/core-libs"
fi
cd "$here/build/aihc-work"
directories="
$here/lib
$here/glue
+OverloadedStrings
$aihc/bin/aihc/src
$aihc/bin/aihc/prim-wiring
$aihc/bin/aihc/compiler/amd64/src
$aihc/bin/aihc/compiler/arm64/src
$aihc/bin/aihc/compiler/fc/src
$aihc/bin/aihc/compiler/grin/src
$aihc/bin/aihc/compiler/lir/src
$aihc/bin/aihc/compiler/llvm/src
$aihc/bin/aihc/compiler/native/src
$aihc/bin/aihc/compiler/th/src
$aihc/bin/aihc/compiler/wasm/src
$aihc/bin/aihc/hackage/disabled
$aihc/bin/aihc/pretty-ui/disabled
$aihc/bin/aihc/libs/package-plan/src
$aihc/bin/aihc/libs/package-plan/src-not-embedded
-OverloadedStrings
$aihc/components/aihc-resolve/src
$aihc/components/aihc-tc/src
$aihc/bin/aihc/libs/hackage/src
$aihc/bin/aihc/libs/doc/src
$aihc/../aihc-parser/src
$aihc/../aihc-parser/src-instances/data
$aihc/../aihc-parser/src-instances/generic
$aihc/../aihc-parser/src-instances/nfdata
$aihc/../aihc-cpp/src
$aihc/../aihc-cabal-syntax/src
"

# AIHC looks for its data files (run-time sources, linker scripts) here.
aihc_datadir="$aihc/bin/aihc"
export aihc_datadir

# Build the command line back to front, so that it ends up in this order.
set -- "$aihc/bin/aihc/exe/Main.hs" "$@"
reversed=""
for directory in $directories; do
	reversed="$directory $reversed"
done
for directory in $reversed; do
	case "$directory" in
	+*) set -- -X "${directory#+}" "$@" ;;
	-*) set -- -X "No${directory#-}" "$@" ;;
	*) set -- -i "$directory" "$@" ;;
	esac
done
# shellcheck disable=SC2086
exec "${AIHC_INTERPRETER:?AIHC_INTERPRETER names the interpreter: run nix run .#run-aihc}" ${AIHC_BOOTSTRAP_FLAGS:-} "$@"
