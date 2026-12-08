# The Linux release executable of AIHC, built on x86_64-linux with the
# toolchain of AIHC's own Linux release, so that it can be the same byte for
# byte as that release.
#
# A build for linux-amd64 on macOS uses a cross toolchain. Its C libraries
# are other derivations than those of AIHC's release, which is built on
# Linux, and they are not the same files. Thus the Linux executable is
# built here on Linux (on a Mac, with the Linux builder of Nix).
#
# scripts/release-builds.sh makes INPUTS, a directory with:
#
#   aihc           AIHC for linux-amd64, cross-compiled on macOS by the
#                  macOS release executable
#   src            vendor/aihc, as git archive gives it
#   cache          the cache of aihc (XDG_CACHE_HOME) from that
#                  cross-compile, with each Hackage package and answer that
#                  the build needs
#   hsc2hs, happy  directories with bin/ and the data directory of each
#                  tool, for linux-amd64, built by the bootstrap
#
# and builds this file:
#
#   nix build --impure --expr 'import ./nix/release-linux.nix {inputs = /path/to/INPUTS;}'
#
# The build has no network: aihc takes each Hackage answer and package from
# the cache (--offline).
#
#   stage1  aihc of INPUTS builds AIHC at -O 2, as the release step of
#           AIHC's own release workflow does
#   stage2  stage1 builds AIHC again; the two must be the same byte for
#           byte. stage2 is the release executable.
{inputs}: let
  pkgs = import ./pkgs.nix {system = "x86_64-linux";};
  wasiSysroot = import ../vendor/aihc/scripts/nix/wasi-sysroot.nix pkgs;

  # The files of INPUTS in the store. Their store path depends only on
  # their contents.
  given = builtins.path {
    path = inputs;
    name = "aihc-release-linux-inputs";
  };

  # As releaseMuslClang of AIHC (scripts/nix/apps.nix): clang for a static
  # musl executable, from pkgsStatic of x86_64-linux. These are the same
  # store paths as those of AIHC's release.
  muslStatic = pkgs.pkgsStatic;
  muslClang = muslStatic.buildPackages.llvmPackages.clang;
  releaseMuslClang = pkgs.writeShellApplication {
    name = "clang";
    text = ''
      link=1
      arguments=("--sysroot=${pkgs.emptyDirectory}")
      for argument in "$@"; do
        case "$argument" in
        -c | -S | -E | -M | -MM | -fsyntax-only | --version | -### | -print-* | --print-*) link=0 ;;
        esac
        case "$argument" in
        --target=x86_64-unknown-linux-gnu | -pie | -no-pie) ;;
        *) arguments+=("$argument") ;;
        esac
      done
      if [ "$link" -eq 1 ]; then
        arguments+=(-static --rtlib=compiler-rt --unwindlib=libunwind "-L${muslStatic.llvmPackages.libunwind}/lib")
      fi
      exec ${muslClang}/bin/${muslClang.targetPrefix}clang "''${arguments[@]}"
    '';
  };
  wasmLd = pkgs.writeShellScriptBin "wasm-ld" ''
    exec ${pkgs.lld}/bin/wasm-ld "$@"
  '';

  # The inputs of AIHC's release-compile-stage on Linux, in its order, but
  # without the preprocessors of nixpkgs: GHC builds those. hsc2hs and happy
  # come from INPUTS, and no other preprocessor is needed.
  tools = [
    releaseMuslClang
    pkgs.bash
    pkgs.coreutils
    pkgs.findutils
    pkgs.gnutar
    pkgs.gzip
    pkgs.gawk
    pkgs.gnused
    pkgs.lz4
    pkgs.llvmPackages.bintools
    pkgs.llvmPackages.clang
    pkgs.llvmPackages.clang-unwrapped
    pkgs.wasm-tools
    pkgs.wasm-component-ld
    wasmLd
    pkgs.gnugrep
    pkgs.diffutils
  ];

  # One stage: AIHC's scripts/self-compile-stage.sh with COMPILER, in a
  # writable copy of the sources. The output has the compiler in bin/aihc
  # and the logs of the build.
  stage = name: compiler: check:
    pkgs.runCommand "aihc-release-linux-amd64-${name}" {nativeBuildInputs = tools;} ''
      # The environment of AIHC's release-compile-stage on Linux.
      export HOME=$TMPDIR
      export GHCRTS=-N
      export LANG=C.UTF-8 LC_ALL=C.UTF-8
      export CPATH=${muslStatic.zlib.dev}/include
      export LIBRARY_PATH=${muslStatic.zlib}/lib
      export AIHC_WASM_CLANG=${pkgs.llvmPackages.clang-unwrapped}/bin/clang
      export AIHC_WASM_SYSROOT=${wasiSysroot}

      # hsc2hs and happy read their templates from their data directories.
      mkdir $TMPDIR/tools
      cat >$TMPDIR/tools/hsc2hs <<EOF
      #!${pkgs.runtimeShell}
      hsc2hs_datadir=${given}/hsc2hs/data exec ${given}/hsc2hs/bin/hsc2hs "\$@"
      EOF
      cat >$TMPDIR/tools/happy <<EOF
      #!${pkgs.runtimeShell}
      happy_lib_datadir=${given}/happy/data exec ${given}/happy/bin/happy "\$@"
      EOF
      chmod +x $TMPDIR/tools/hsc2hs $TMPDIR/tools/happy
      export AIHC_HSC2HS=$TMPDIR/tools/hsc2hs AIHC_HAPPY=$TMPDIR/tools/happy

      # self-compile-stage.sh writes into its checkout, and aihc into its
      # cache.
      cp -r ${given}/src src
      cp -r ${given}/cache $TMPDIR/cache
      chmod -R u+w src $TMPDIR/cache
      cd src
      patchShebangs scripts >/dev/null

      # The build has no network. An answer of Hackage that can change has
      # expired in the cache, since the files of the store are from 1970:
      # aihc must take it from the cache all the same.
      grep -q -- '--target "$target" -O "$level"$' scripts/self-compile-stage.sh
      sed -i 's/--target "$target" -O "$level"$/& --offline/' scripts/self-compile-stage.sh
      grep -q -- '-O "$level" --offline$' scripts/self-compile-stage.sh

      status=0
      AIHC=${compiler} bash scripts/self-compile-stage.sh \
        --target linux-amd64 -O 2 --embed-core-libs --timeout 86400 \
        --work-dir $TMPDIR/work --cache-dir $TMPDIR/cache \
        --output $out/bin/aihc || status=$?
      mkdir -p $out
      cp -r $TMPDIR/work/logs $out/logs
      if [ "$status" -ne 0 ]; then
        tail -n 60 $out/logs/aihc.log
        exit "$status"
      fi
      ${check}
    '';

  stage1 = stage "stage1" "${given}/aihc" "";
  stage2 = stage "stage2" "${stage1}/bin/aihc" ''
    if ! cmp ${stage1}/bin/aihc $out/bin/aihc; then
      echo "Stage 1 and stage 2 are not the same." >&2
      exit 1
    fi
  '';
in {
  inherit stage1 stage2;
}
