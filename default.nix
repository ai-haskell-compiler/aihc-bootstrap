# Everything this repository runs, from the nixpkgs that AIHC pins
# (nix/pkgs.nix). Nothing else needs to be installed but Nix.
#
#   nix-shell --pure --run 'make bootstrap'          shell (shell.nix)
#   nix-shell default.nix --pure -A ghc             GHC, for expected outputs
#   nix-build -A release-env.linux-amd64             scripts/release-toolchain.sh
{pkgs ? import ./nix/pkgs.nix {}}: let
  wasiSysroot = import ./vendor/aihc/scripts/nix/wasi-sysroot.nix pkgs;
in {
  # The interpreter, its tests and the bootstrap. clang is the C compiler
  # on every system: the Makefile's cc, and the clang that AIHC runs.
  shell = (pkgs.mkShell.override {stdenv = pkgs.clangStdenv;}) {
    packages = [
      pkgs.gnumake
      pkgs.python3
      # bootstrap.py times each package with time -p.
      pkgs.time
      pkgs.git
      pkgs.cacert
      # The tools AIHC runs beside clang: llvm-ar, lz4 for embedded core
      # libraries, and the wasm toolchain of Template Haskell splices.
      pkgs.llvm
      pkgs.lz4
      pkgs.lld
      pkgs.wasm-tools
      pkgs.wasm-component-ld
    ];
    # zlib's C library, for the zlib package of bootstrap.py --full.
    buildInputs = [pkgs.zlib];
    AIHC_WASM_CLANG = "${pkgs.llvmPackages.clang-unwrapped}/bin/clang";
    AIHC_WASM_SYSROOT = wasiSysroot;
    AIHC_LLVM_AR = "${pkgs.llvm}/bin/llvm-ar";
    # Python fetches from Hackage over HTTPS.
    SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
    LANG = "C.UTF-8";
    LC_ALL = "C.UTF-8";
  };

  # The interpreter with GCC instead of clang: CI builds and tests it with
  # both, as strict C99 should build with any compiler.
  gcc = (pkgs.mkShell.override {stdenv = pkgs.gccStdenv;}) {
    packages = [pkgs.gnumake];
  };

  # The GHC that the interpreter is compared with: it writes the expected
  # outputs of the tests and src/unicode_table.h (scripts/gen-unicode.hs).
  ghc = pkgs.mkShellNoCC {
    packages = [pkgs.haskell.compiler.ghc912];
  };

  # The C toolchains of the release executables (nix/release-toolchain.nix).
  release-env = import ./nix/release-toolchain.nix {inherit pkgs wasiSysroot;};
}
