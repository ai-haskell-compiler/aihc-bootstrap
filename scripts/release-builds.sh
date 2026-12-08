#!/usr/bin/env bash
# The release builds of AIHC from the compiler of a bootstrap.
#
#   scripts/release-builds.sh STAGE1 OUT
#
# STAGE1 is the aihc of `nix build .#bootstrap-stage1` (bin/aihc). In OUT:
#
# 1. hsc2hs and happy, built from Hackage by STAGE1 (tools/).
# 2. AIHC at -O 2 for apple-arm64, built by STAGE1 (aihc-macos-a).
# 3. The same, built by that executable (aihc-macos-b). The two must be the
#    same byte for byte.
# 4. AIHC for linux-amd64, built by aihc-macos-a (aihc-linux).
# 5. hsc2hs for each target, built by aihc-macos-a (hsc2hs-TARGET): a
#    release file, with bin/hsc2hs and lib/template-hsc.h.
#
# The AIHC builds run with AIHC's own scripts/self-compile-stage.sh, in a
# copy of vendor/aihc. Each build runs in an environment that has nothing of
# the host but HOME: the
# Nix paths of the dev shell, and the release toolchain of the target
# (nix/release-toolchain.nix). These builds fetch their sources from Hackage.
# They run on macOS, the Linux one with a cross compiler.
set -euo pipefail

stage1=$(cd "$(dirname "${1:?usage: release-builds.sh STAGE1 OUT}")" && pwd)/$(basename "$1")
out=${2:?usage: release-builds.sh STAGE1 OUT}
mkdir -p "$out"
out=$(cd "$out" && pwd)
here=$(cd "$(dirname "$0")/.." && pwd)
cd "$here"

for target in apple-arm64 linux-amd64; do
	nix build ".#release-env-$target" -o "$out/toolchain-$target.sh"
done
# shellcheck disable=SC2016 # The dev shell expands it.
dev_path=$(nix develop --command sh -c 'echo "$PATH"' | tr : '\n' | grep '^/nix/store/' | paste -sd: -)

# Runs a command with nothing of the host, in the environment of a target.
clean() { # target command...
	local target=$1
	shift
	# shellcheck disable=SC2016 # The inner shell expands them.
	env -i HOME="$HOME" PATH="$dev_path" \
		AIHC_HSC2HS="$out/tools/hsc2hs.sh" AIHC_HAPPY="$out/tools/happy.sh" \
		bash -c '. "$0"; exec "$@"' "$out/toolchain-$target.sh" "$@"
}

# A copy of vendor/aihc: self-compile-stage.sh writes into its checkout.
checkout() { # name
	rm -rf "${out:?}/${1:?}"
	mkdir -p "$out/$1"
	(cd vendor/aihc && git archive --format=tar HEAD) | tar -x -C "$out/$1"
	echo "$out/$1"
}

# 1. The tools, from Hackage. STAGE1 does not carry the core libraries or
# the runtime headers: they come from vendor/aihc. The packages under
# hsc2hs need hsc2hs, so it is built with the interpreted one, as the
# bootstrap does (scripts/hsc2hs.sh, with the sources of
# scripts/fetch-sources.py through the C preprocessor as in
# scripts/bootstrap.py); happy is then built with the hsc2hs built here.
interpreter=$(nix build .#interpreter --print-out-paths --no-link)/bin/aihc-bootstrap
tool() { # name release hsc2hs
	clean apple-arm64 env XDG_CACHE_HOME="$out/tools/cache" \
		AIHC_CORE_LIBS_ROOT="$here/vendor/aihc" aihc_datadir="$here/vendor/aihc/bin/aihc" \
		AIHC_HSC2HS="$3" HSC2HS_SOURCES="$out/tools/hsc2hs-interpreted" \
		AIHC_INTERPRETER="$interpreter" AIHC_HAPPY="$here/scripts/missing-tool.sh" \
		"$stage1" build "$2" --store "$out/tools/store" --build-root "$out/tools/build-$1" \
		-O 1 -o "$out/tools/$1/bin" >"$out/tools/$1.log" 2>&1
}
if [ ! -x "$out/tools/hsc2hs/bin/hsc2hs" ]; then
	sources=$(nix build .#bootstrap-sources --print-out-paths --no-link)
	rm -rf "$out/tools"
	mkdir -p "$out/tools"
	cp -R "$sources/tools/hsc2hs-0.68.10" "$out/tools/hsc2hs-interpreted"
	chmod -R u+w "$out/tools/hsc2hs-interpreted"
	(cd "$out/tools/hsc2hs-interpreted/src" && find . -name '*.hs') | while read -r file; do
		mkdir -p "$(dirname "$out/tools/hsc2hs-interpreted/pp/$file")"
		clean apple-arm64 cc -E -P -w -undef -traditional -x c '-DMIN_VERSION_base(a,b,c)=1' \
			'-DMIN_VERSION_process(a,b,c)=1' -D__GLASGOW_HASKELL__=912 -Ddarwin_HOST_OS \
			"$out/tools/hsc2hs-interpreted/src/$file" -o "$out/tools/hsc2hs-interpreted/pp/$file"
	done
	tool hsc2hs hsc2hs-0.68.10 "$here/scripts/hsc2hs.sh"
fi
hackage=$out/tools/cache/aihc/hackage
cat >"$out/tools/hsc2hs.sh" <<EOF
#!/bin/sh
# hsc2hs 0.68.10, built by the bootstrap, with its template.
hsc2hs_datadir=$hackage/hsc2hs-0.68.10/data
export hsc2hs_datadir
exec $out/tools/hsc2hs/bin/hsc2hs "\$@"
EOF
cat >"$out/tools/happy.sh" <<EOF
#!/bin/sh
# happy 2.1.7, built by the bootstrap, with the templates of happy-lib.
happy_lib_datadir=$hackage/happy-lib-2.1.7/data
export happy_lib_datadir
exec $out/tools/happy/bin/happy "\$@"
EOF
chmod +x "$out/tools/hsc2hs.sh" "$out/tools/happy.sh"
test -f "$hackage/hsc2hs-0.68.10/data/template-hsc.h"
if [ ! -x "$out/tools/happy/bin/happy" ]; then
	tool happy happy-2.1.7 "$out/tools/hsc2hs.sh"
fi
test -d "$hackage/happy-lib-2.1.7/data"

stage() { # name compiler target
	local name=$1 compiler=$2 target=$3 source
	if [ -f "$out/aihc-$name" ]; then
		return
	fi
	source=$(checkout "checkout-$name")
	(cd "$source" && clean "$target" env AIHC="$compiler" scripts/self-compile-stage.sh \
		--target "$target" -O 2 --embed-core-libs --work-dir "$out/work-$name" \
		--cache-dir "$out/cache-$name" --output "$out/aihc-$name.part") >"$out/$name.log" 2>&1
	mv "$out/aihc-$name.part" "$out/aihc-$name"
	echo "$name done"
}

# 2-4. The release stages.
stage macos-a "$stage1" apple-arm64
stage macos-b "$out/aihc-macos-a" apple-arm64
cmp "$out/aihc-macos-a" "$out/aihc-macos-b"
echo "The two macOS builds are the same."
stage linux "$out/aihc-macos-a" linux-amd64

# 5. hsc2hs for the users of the release, built as the tools are, but by the
# release compiler and with the toolchain of each target. The flag
# in-ghc-tree makes hsc2hs look for its template in ../lib from its
# executable, so the files of a release can go in any directory. The release
# compiler has its core libraries, and the packages under hsc2hs run the
# hsc2hs of the tools.
release_hsc2hs() { # target
	local target=$1
	local dir=$out/hsc2hs-$target
	if [ -x "$dir/bin/hsc2hs" ]; then
		return
	fi
	rm -rf "$dir" "$dir.part"
	clean "$target" env XDG_CACHE_HOME="$out/tools/cache" \
		"$out/aihc-macos-a" build hsc2hs-0.68.10 --target "$target" \
		--constraint 'hsc2hs +in-ghc-tree' --store "$out/hsc2hs-store" \
		--build-root "$out/build-hsc2hs-$target" -O 1 -o "$dir.part/bin" \
		>"$out/hsc2hs-$target.log" 2>&1
	mkdir -p "$dir.part/lib"
	cp "$hackage/hsc2hs-0.68.10/data/template-hsc.h" "$dir.part/lib/"
	mv "$dir.part" "$dir"
	echo "hsc2hs-$target done"
}
release_hsc2hs apple-arm64
release_hsc2hs linux-amd64

# The checks of AIHC's own release workflow (.github/workflows/release.yml),
# for AIHC and hsc2hs.
checks=$(checkout checkout-checks)
for executable in aihc-macos-a aihc-linux hsc2hs-apple-arm64/bin/hsc2hs hsc2hs-linux-amd64/bin/hsc2hs; do
	(cd "$checks" && scripts/check-build-paths.sh "$out/$executable" "$here" "$out" "$HOME")
done
# The macOS executables load only libraries of macOS, and run on macOS 12.
for executable in aihc-macos-a hsc2hs-apple-arm64/bin/hsc2hs; do
	otool -L "$out/$executable" | tail -n +2 | awk '{print $1}' | while read -r library; do
		case "$library" in
		/usr/lib/* | /System/*) ;;
		*)
			echo "$executable loads $library, which is not a library of macOS." >&2
			exit 1
			;;
		esac
	done
	minimum=$(otool -l "$out/$executable" | awk '/LC_BUILD_VERSION/ {found = 1} found && $1 == "minos" {print $2; exit}')
	[ "$minimum" = 12.0 ] || {
		echo "$executable needs macOS $minimum, not 12.0." >&2
		exit 1
	}
done
# The Linux executables have no program interpreter and no shared library.
for executable in aihc-linux hsc2hs-linux-amd64/bin/hsc2hs; do
	if clean apple-arm64 readelf -l -d "$out/$executable" | grep -E 'INTERP|NEEDED'; then
		echo "$executable is not a static executable." >&2
		exit 1
	fi
done
# The macOS executable builds and runs an example, with the core libraries
# it carries.
(cd "$checks" && clean apple-arm64 scripts/release-smoke-test.sh --aihc "$out/aihc-macos-a" --target apple-arm64)
# The macOS hsc2hs, in another directory, finds its template and writes the
# size of a C type.
smoke=$(mktemp -d)
cp -R "$out/hsc2hs-apple-arm64" "$smoke/hsc2hs"
printf 'module Size where\nsize :: Int\nsize = #{size int}\n' >"$smoke/Size.hsc"
(cd "$smoke" && clean apple-arm64 "$smoke/hsc2hs/bin/hsc2hs" --cross-compile --cc=clang Size.hsc)
grep -qxF 'size = (4)' "$smoke/Size.hs" || {
	echo "hsc2hs-apple-arm64 did not write the size of int:" >&2
	cat "$smoke/Size.hs" >&2
	exit 1
}
rm -rf "$smoke"
echo "The checks passed."
