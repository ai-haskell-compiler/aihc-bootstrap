# The tools with which an AIHC that the bootstrap built makes AIHC's release
# executables, as AIHC's own release does (scripts/nix/apps.nix of AIHC):
# from the nixpkgs that AIHC pins, and so from the commit of vendor/aihc.
#
# Each attribute is a shell file to source before AIHC's
# scripts/self-compile-stage.sh:
#
#   apple-arm64   Nix's clang and bintools, and a static zlib for macOS 11
#                 (selfCompileEnvironment of AIHC).
#   linux-amd64   A static musl clang with compiler-rt, LLVM's libunwind and
#                 libc++, and a static zlib (releaseMuslClang of AIHC), as a
#                 cross compiler on any host, and Node.js for the splices.
#                 Its C libraries are other builds than those of AIHC's
#                 release. Thus it makes only the inputs of the Linux
#                 release executable, which nix/release-linux.nix builds.
#
# Both have the tools AIHC needs beside clang: lz4 and llvm-ar for embedded
# core libraries, and the wasm toolchain that Template Haskell splices are
# compiled with. hsc2hs is not here: AIHC_HSC2HS names one that the
# bootstrap built (see the README).
#
# pkgs is the nixpkgs that AIHC pins (nix/pkgs.nix), and wasiSysroot AIHC's
# sysroot for WASI from it (nix/outputs.nix).
{
  pkgs,
  wasiSysroot,
}: let
  common = ''
    # A host may name its own clang or SDK for AIHC: those would take the
    # place of the toolchain here.
    unset AIHC_APPLE_CLANG AIHC_APPLE_SDK
    export AIHC_WASM_CLANG=${pkgs.llvmPackages.clang-unwrapped}/bin/clang
    export AIHC_WASM_SYSROOT=${wasiSysroot}
    export AIHC_LLVM_AR=${pkgs.llvm}/bin/llvm-ar
    export PATH=${pkgs.lld}/bin:${pkgs.wasm-tools}/bin:${pkgs.wasm-component-ld}/bin:${pkgs.lz4.out}/bin:$PATH
    export LANG=C.UTF-8 LC_ALL=C.UTF-8
    # The certificates with which AIHC fetches from Hackage, as AIHC's own
    # release has them. nix develop leaves SSL_CERT_FILE empty, and an AIHC
    # built at -O2 then trusts no certificate at all.
    export SSL_CERT_FILE=''${SSL_CERT_FILE:-${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt}
  '';

  # zlib for macOS 11, as AIHC links it: the executable then loads no
  # zlib of the system.
  macosZlib = pkgs.zlib.overrideAttrs (old: {
    buildInputs = (old.buildInputs or []) ++ [(pkgs.darwinMinVersionHook "11.0")];
  });

  musl = pkgs.pkgsCross.musl64.pkgsStatic;
  muslClang = musl.buildPackages.llvmPackages.clang;
  # AIHC runs clang with --target=x86_64-unknown-linux-gnu, and with -pie or
  # -no-pie. This clang drops them and links statically; static linking
  # with libc++ needs the unwinder of LLVM. A cross clang ignores
  # LIBRARY_PATH, so the static zlib is given with -L.
  linuxClang = pkgs.writeShellScriptBin "clang" ''
    link=1
    arguments=()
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
      arguments+=(-static --rtlib=compiler-rt --unwindlib=libunwind
        -L${musl.llvmPackages.libunwind}/lib -L${musl.zlib}/lib)
    fi
    exec ${muslClang}/bin/x86_64-unknown-linux-musl-clang "''${arguments[@]}"
  '';
in {
  apple-arm64 = pkgs.writeText "aihc-release-env-apple-arm64.sh" ''
    export PATH=${pkgs.llvmPackages.clang}/bin:${pkgs.llvmPackages.bintools}/bin:$PATH
    export CPATH=${macosZlib.dev}/include
    export LIBRARY_PATH=${macosZlib.static}/lib
    ${common}
  '';
  linux-amd64 = pkgs.writeText "aihc-release-env-linux-amd64.sh" ''
    export PATH=${linuxClang}/bin:$PATH
    # A build for another system runs its Template Haskell splices in
    # AIHC's WebAssembly engine, which runs in Node.js.
    export AIHC_NODE=${pkgs.nodejs_24}/bin/node
    export CPATH=${musl.zlib.dev}/include
    export LIBRARY_PATH=${musl.zlib}/lib
    ${common}
  '';
}
