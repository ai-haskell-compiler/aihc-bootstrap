#!/usr/bin/env bash
# The release builds of AIHC from the compiler of a bootstrap.
#
#   scripts/release-builds.sh STAGE1 OUT
#
# STAGE1 is the aihc of `nix build .#bootstrap-stage1` (bin/aihc). In OUT:
#
# 1. hsc2hs, built from Hackage by STAGE1 (tools/, laid out in
#    hsc2hs-apple-arm64/).
# 2. AIHC at -O 2 for apple-arm64, built by STAGE1 (aihc-macos-a).
# 3. The same, built by that executable (aihc-macos-b). The two must be the
#    same byte for byte.
# 4. hsc2hs for linux-amd64, built by aihc-macos-a (tools-linux/, laid out
#    in hsc2hs-linux-amd64/).
# 5. AIHC for linux-amd64, built by aihc-macos-a with a cross compiler
#    (aihc-linux-cross). It fills the cache of aihc with each Hackage
#    package and answer that a build for linux-amd64 needs.
# 6. AIHC for linux-amd64, built on x86_64-linux by aihc-linux-cross, and
#    again by that executable (nix/release-linux.nix). The two must be the
#    same byte for byte (aihc-linux).
#
# Steps 1 to 5 run with AIHC's own scripts/self-compile-stage.sh, in a copy
# of vendor/aihc, in an environment that has nothing of the host but HOME:
# the Nix paths of the dev shell, and the release toolchain of the target
# (nix/release-toolchain.nix). These builds fetch their sources from Hackage.
# The configuration directory is an empty one of OUT, so that the settings
# of the user's build cache (~/.config/aihc/cache.toml) take no part.
#
# No package of these builds has a grammar for happy: only pretty-show
# does, which only AIHC's tests need. AIHC 0.3.6 cannot build happy-lib
# 2.1.7 (its sublibraries import a module that another one reexports), so
# there is no happy, and a build that wanted one would stop.
#
# hsc2hs-TARGET/ has bin/hsc2hs (scripts/hsc2hs-wrapper.sh), which runs
# libexec/hsc2hs with the template and licence of share/hsc2hs. These two
# directories are released beside AIHC (scripts/package-release.sh), and
# the checks of step 7 hold for them too.
#
# Step 6 runs in the Nix sandbox, without the network, on the Linux builder
# of Nix: on a Mac, Determinate Nix has one. Its toolchain is that of AIHC's
# own Linux release. A cross compiler links C libraries that are other
# builds than those of AIHC's release, so its executable cannot be the same
# as AIHC's.
set -euo pipefail

stage1=$(cd "$(dirname "${1:?usage: release-builds.sh STAGE1 OUT}")" && pwd)/$(basename "$1")
out=${2:?usage: release-builds.sh STAGE1 OUT}
mkdir -p "$out/config"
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
	env -i HOME="$HOME" PATH="$dev_path" XDG_CONFIG_HOME="$out/config" \
		AIHC_HSC2HS="$out/hsc2hs-apple-arm64/bin/hsc2hs" AIHC_HAPPY="$here/scripts/missing-tool.sh" \
		bash -c '. "$0"; exec "$@"' "$out/toolchain-$target.sh" "$@"
}

# A copy of vendor/aihc: self-compile-stage.sh writes into its checkout.
checkout() { # name
	rm -rf "${out:?}/${1:?}"
	mkdir -p "$out/$1"
	(cd vendor/aihc && git archive --format=tar HEAD) | tar -x -C "$out/$1"
	echo "$out/$1"
}

# 1. hsc2hs, from Hackage. STAGE1 does not carry the core libraries or the
# runtime headers: they come from vendor/aihc. The packages under hsc2hs
# need hsc2hs, so it is built with the interpreted one, as the bootstrap
# does (scripts/hsc2hs.sh, with the sources of scripts/fetch-sources.py
# through the C preprocessor as in scripts/bootstrap.py).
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
# The directory of a release of hsc2hs: its executable, and its template
# and licence from the Hackage package that AIHC fetched for the build.
hsc2hs_layout() { # target tools
	local directory=$out/hsc2hs-$1 package=$2/cache/aihc/hackage/hsc2hs-0.68.10
	rm -rf "$directory"
	mkdir -p "$directory/bin" "$directory/libexec" "$directory/share/hsc2hs"
	cp "$2/hsc2hs/bin/hsc2hs" "$directory/libexec/hsc2hs"
	cp "$package/data/template-hsc.h" "$package/LICENSE" "$directory/share/hsc2hs/"
	cp "$here/scripts/hsc2hs-wrapper.sh" "$directory/bin/hsc2hs"
	chmod 755 "$directory/bin/hsc2hs"
}
hsc2hs_layout apple-arm64 "$out/tools"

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

# 2-3. The macOS release stages.
stage macos-a "$stage1" apple-arm64
stage macos-b "$out/aihc-macos-a" apple-arm64
cmp "$out/aihc-macos-a" "$out/aihc-macos-b"
echo "The two macOS builds are the same."

# 4. hsc2hs for linux-amd64, for step 6. aihc-macos-a carries the core
# libraries, and the hsc2hs of step 1 runs for the packages under it.
linux_tool() { # name release
	clean linux-amd64 env XDG_CACHE_HOME="$out/tools-linux/cache" \
		AIHC_HAPPY="$here/scripts/missing-tool.sh" \
		"$out/aihc-macos-a" build "$2" --target linux-amd64 --store "$out/tools-linux/store" \
		--build-root "$out/tools-linux/build-$1" -O 1 -o "$out/tools-linux/$1/bin" \
		>"$out/tools-linux/$1.log" 2>&1
}
mkdir -p "$out/tools-linux"
if [ ! -x "$out/tools-linux/hsc2hs/bin/hsc2hs" ]; then
	linux_tool hsc2hs hsc2hs-0.68.10
fi
hsc2hs_layout linux-amd64 "$out/tools-linux"

# 5. The cross compiler for step 6, and the cache of aihc for its build.
stage linux-cross "$out/aihc-macos-a" linux-amd64

# 6. The Linux release executable, built on Linux. Nix copies the inputs
# into the store, where their path depends only on their contents.
inputs=$out/linux-inputs
rm -rf "$inputs"
mkdir -p "$inputs/cache/aihc" "$inputs/hsc2hs"
cp "$out/aihc-linux-cross" "$inputs/aihc"
(cd vendor/aihc && git archive --format=tar HEAD) | (mkdir "$inputs/src" && tar -x -C "$inputs/src")
cp -R "$out/cache-linux-cross/aihc/hackage" "$out/cache-linux-cross/aihc/hackage-query" "$inputs/cache/aihc/"
cp -R "$out/tools-linux/hsc2hs/bin" "$inputs/hsc2hs/bin"
cp -R "$out/tools-linux/cache/aihc/hackage/hsc2hs-0.68.10/data" "$inputs/hsc2hs/data"
nix build --impure -L -o "$out/linux-result" \
	--expr "(import $here/nix/release-linux.nix {inputs = $inputs;}).stage2"
cp "$out/linux-result/bin/aihc" "$out/aihc-linux"
chmod u+w "$out/aihc-linux"
echo "The two Linux builds are the same."

# The checks of AIHC's own release workflow (.github/workflows/release.yml).
checks=$(checkout checkout-checks)
# They hold for the hsc2hs of each target as well.
macos=("$out/aihc-macos-a" "$out/hsc2hs-apple-arm64/libexec/hsc2hs")
linux=("$out/aihc-linux" "$out/hsc2hs-linux-amd64/libexec/hsc2hs")
for executable in "${macos[@]}" "${linux[@]}"; do
	# A build directory of Nix on macOS is in an executable when a C library
	# of a cross toolchain was built there.
	(cd "$checks" && scripts/check-build-paths.sh "$executable" "$here" "$out" "$HOME" /nix/var/nix/builds)
done
for executable in "${macos[@]}"; do
	# A macOS executable loads only libraries of macOS, and runs on macOS 12.
	otool -L "$executable" | tail -n +2 | awk '{print $1}' | while read -r library; do
		case "$library" in
		/usr/lib/* | /System/*) ;;
		*)
			echo "$executable loads $library, which is not a library of macOS." >&2
			exit 1
			;;
		esac
	done
	minimum=$(otool -l "$executable" | awk '/LC_BUILD_VERSION/ {found = 1} found && $1 == "minos" {print $2; exit}')
	[ "$minimum" = 12.0 ] || {
		echo "$executable needs macOS $minimum, not 12.0." >&2
		exit 1
	}
done
# A Linux executable has no program interpreter and no shared library.
for executable in "${linux[@]}"; do
	if clean apple-arm64 readelf -l -d "$executable" | grep -E 'INTERP|NEEDED'; then
		echo "$executable is not a static executable." >&2
		exit 1
	fi
done
# The macOS executable builds and runs an example, with the core libraries
# it carries.
(cd "$checks" && clean apple-arm64 scripts/release-smoke-test.sh --aihc "$out/aihc-macos-a" --target apple-arm64)
echo "The checks passed."

# Each executable must be the same byte for byte as the one of AIHC's own
# release of the same version. The .gz files are then the same too: AIHC's
# release workflow runs gzip -9 -n with the GNU gzip of its pinned nixpkgs,
# which stores no name or time, and scripts/package-release.sh does the
# same (the .gz files of 0.3.6 were the same byte for byte). Only another
# gzip, such as that of macOS, can compress the same file to other bytes.
version=$(sed -n 's/^version: *//p' vendor/aihc/bin/aihc/aihc.cabal)
status=0
for pair in apple-arm64:macos-a linux-amd64:linux; do
	target=${pair%%:*}
	name=${pair#*:}
	curl -fsSL "https://github.com/ai-haskell-compiler/aihc/releases/download/v$version/aihc-$version-$target.gz" |
		gzip -dc >"$out/aihc-release-$target"
	if cmp -s "$out/aihc-$name" "$out/aihc-release-$target"; then
		echo "aihc-$name is the same as aihc-$version-$target of AIHC's release."
	else
		echo "aihc-$name is not the same as aihc-$version-$target of AIHC's release." >&2
		status=1
	fi
done
exit "$status"
