# The outputs of the flake for one system, from the nixpkgs that AIHC pins.
{pkgs}: let
  inherit (pkgs) lib;
  root = ../.;
  wasiSysroot = import ../vendor/aihc/scripts/nix/wasi-sysroot.nix pkgs;

  # The interpreter, built with the C compiler of a stdenv. Strict C99
  # builds with any compiler; the checks build it with clang and GCC.
  # `flags` are more flags for the compiler.
  interpreterWith = stdenv: flags:
    stdenv.mkDerivation {
      pname = "aihc-bootstrap";
      version = "0";
      src = lib.fileset.toSource {
        inherit root;
        fileset = ../src;
      };
      buildPhase = ''
        runHook preBuild
        $CC -std=c99 -pedantic -Wall -Wextra -Werror -g -O2 ${flags} \
          -o aihc-bootstrap src/*.c -lm -lpthread
        runHook postBuild
      '';
      installPhase = ''
        runHook preInstall
        install -Dm755 aihc-bootstrap $out/bin/aihc-bootstrap
        runHook postInstall
      '';
      meta.mainProgram = "aihc-bootstrap";
    };

  # Which way the branches of the interpreter go when it runs the tests:
  # an interpreter that counts them runs tests/run.sh. clang then lays the
  # machine out for the paths that are taken, which makes it about a tenth
  # faster. The counts depend on where memory happens to be, so two builds
  # of the interpreter need not be the same byte for byte; what it
  # computes does not change.
  profile =
    pkgs.runCommand "aihc-bootstrap-profile" {
      nativeBuildInputs = [pkgs.llvm];
    } ''
      cp -r ${lib.fileset.toSource {
        inherit root;
        fileset = lib.fileset.unions [../tests ../lib];
      }}/. .
      chmod -R u+w .
      mkdir build counts
      LLVM_PROFILE_FILE=$PWD/counts/%p.profraw \
        AIHC_INTERPRETER=${lib.getExe (interpreterWith pkgs.clangStdenv "-fprofile-instr-generate")} \
        sh tests/run.sh
      llvm-profdata merge -o $out counts
    '';

  # clang everywhere: the interpreter of the apps, and the C compiler that
  # AIHC runs.
  interpreter = interpreterWith pkgs.clangStdenv "-fprofile-instr-use=${profile}";

  # tests/run.sh with an interpreter; gcEvery collects after every that
  # many bytes, so that a value freed too early is found at once.
  testsWith = name: interp: gcEvery:
    pkgs.runCommand name {} ''
      cp -r ${lib.fileset.toSource {
        inherit root;
        fileset = lib.fileset.unions [../tests ../lib];
      }}/. .
      chmod -R u+w .
      # Some tests write their files to build/.
      mkdir build
      ${lib.optionalString (gcEvery != null) "export AIHC_GC_EVERY=${toString gcEvery}"}
      AIHC_INTERPRETER=${lib.getExe interp} sh tests/run.sh
      touch $out
    '';

  # Everything the scripts run, and nothing of the host: the apps do not
  # inherit its PATH.
  tools = [
    pkgs.bash
    pkgs.coreutils
    pkgs.diffutils
    pkgs.findutils
    # The configure scripts of packages such as time run awk.
    pkgs.gawk
    pkgs.gnugrep
    pkgs.gnused
    pkgs.gnutar
    pkgs.gzip
    pkgs.python3
    # bootstrap.py times each package with time -p.
    pkgs.time
    pkgs.llvmPackages.clang
    # The tools AIHC runs beside clang: llvm-ar, lz4 for embedded core
    # libraries, and the wasm toolchain of Template Haskell splices.
    pkgs.llvm
    pkgs.lz4.out
    pkgs.lld
    pkgs.wasm-tools
    pkgs.wasm-component-ld
  ];
  environment = {
    AIHC_WASM_CLANG = "${pkgs.llvmPackages.clang-unwrapped}/bin/clang";
    AIHC_WASM_SYSROOT = "${wasiSysroot}";
    AIHC_LLVM_AR = "${pkgs.llvm}/bin/llvm-ar";
    # zlib's C library, for the zlib package of bootstrap.py --full.
    CPATH = "${pkgs.zlib.dev}/include";
    LIBRARY_PATH = "${pkgs.zlib}/lib";
    # Python fetches from Hackage over HTTPS.
    SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
    LANG = "C.UTF-8";
    LC_ALL = "C.UTF-8";
  };
  # A host may name its own clang or SDK for AIHC, which AIHC would then
  # run in place of the clang of the flake.
  hostOverrides = ["AIHC_APPLE_CLANG" "AIHC_APPLE_SDK"];
  exports =
    ''
      unset ${lib.concatStringsSep " " hostOverrides}
    ''
    + lib.concatStrings (lib.mapAttrsToList (name: value: ''
        export ${name}=${lib.escapeShellArg value}
      '')
      environment);

  # An app runs a script of the checkout it is started in, which holds
  # build/, with the interpreter of this flake.
  app = name: command: let
    script = pkgs.writeShellApplication {
      inherit name;
      runtimeInputs = tools;
      inheritPath = false;
      text = ''
        if [ ! -f scripts/bootstrap.py ] || [ ! -f vendor/aihc/flake.lock ]; then
          echo "$0: run this in the checkout of aihc-bootstrap, with its submodules" >&2
          exit 1
        fi
        ${exports}
        export AIHC_INTERPRETER=${lib.getExe interpreter}
        ${command}
      '';
    };
  in {
    type = "app";
    program = lib.getExe script;
    meta.description = "Runs ${command}";
    passthru = {inherit script;};
  };
  apps = {
    bootstrap = app "bootstrap" ''exec python3 scripts/bootstrap.py "$@"'';
    bootstrap-tui = app "bootstrap-tui" ''exec python3 scripts/bootstrap-tui.py "$@"'';
    run-aihc = app "run-aihc" ''exec sh scripts/run-aihc.sh "$@"'';
    survey = app "survey" ''AIHC_BOOTSTRAP_FLAGS=--survey exec sh scripts/run-aihc.sh "$@"'';
    package-release = app "package-release" ''exec sh scripts/package-release.sh "$@"'';
  };

  releaseEnv = import ./release-toolchain.nix {inherit pkgs wasiSysroot;};

  bootstrap = import ./bootstrap.nix {inherit pkgs interpreter tools exports;};

  # The linters of the repository's own files.
  lint =
    pkgs.runCommand "lint" {
      nativeBuildInputs = [pkgs.alejandra pkgs.statix pkgs.shellcheck pkgs.actionlint];
    } ''
      cd ${lib.fileset.toSource {
        inherit root;
        fileset = lib.fileset.unions [
          ../flake.nix
          ../nix
          ../scripts
          ../tests/run.sh
          ../.github
        ];
      }}
      alejandra -q -c flake.nix nix
      statix check .
      shellcheck scripts/*.sh tests/run.sh
      actionlint .github/workflows/*.yml
      touch $out
    '';
in {
  packages = {
    default = interpreter;
    inherit interpreter;
    # The bootstrap in the sandbox (nix/bootstrap.nix).
    bootstrap-sources = bootstrap.sources;
    bootstrap-stage0 = bootstrap.stage0;
    bootstrap-stage1 = bootstrap.stage1;
    # The C toolchains of the release executables (nix/release-toolchain.nix).
    release-env-apple-arm64 = releaseEnv.apple-arm64;
    release-env-linux-amd64 = releaseEnv.linux-amd64;
  };

  apps = builtins.mapAttrs (_: a: builtins.removeAttrs a ["passthru"]) apps;

  checks =
    {
      tests-clang = testsWith "tests-clang" interpreter null;
      tests-gcc = testsWith "tests-gcc" (interpreterWith pkgs.gccStdenv "") null;
      tests-gc = testsWith "tests-gc" interpreter 100000;
      inherit lint;
    }
    # The apps are built, so that shellcheck reads them.
    // lib.mapAttrs' (name: a: lib.nameValuePair "app-${name}" a.passthru.script) apps;

  devShells = {
    # The tools of the apps, for work by hand in the checkout.
    default = pkgs.mkShellNoCC ({
        packages = tools ++ [interpreter pkgs.git];
        AIHC_INTERPRETER = lib.getExe interpreter;
        shellHook = "unset ${lib.concatStringsSep " " hostOverrides}";
      }
      // environment);
    # The GHC that the interpreter is compared with: it writes the expected
    # outputs of the tests and src/unicode_table.h (scripts/gen-unicode.hs).
    ghc = pkgs.mkShellNoCC {
      packages = [pkgs.haskell.compiler.ghc912];
    };
  };

  formatter = pkgs.alejandra;
}
