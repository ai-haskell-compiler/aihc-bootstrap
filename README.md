# aihc-bootstrap

A Haskell interpreter in C99 whose only job is to run
[AIHC](https://github.com/ai-haskell-compiler/aihc), so that AIHC can be
bootstrapped from a C compiler.

## Rules

- As simple as possible. Readability always wins over performance.
- Support only the Haskell that AIHC and its dependencies need.
- Strict C99 (`-std=c99 -pedantic -Wall -Wextra -Werror`), clean under both GCC
  and Clang.
- No readable error messages, no defence against bad input.

## Nix

Nix is the only program that needs to be installed. Everything goes through
the flake, whose tools come from the nixpkgs that AIHC pins
(`vendor/aihc/flake.lock`), and none from the host:

```sh
git submodule update --init --recursive   # without git: nix run nixpkgs#git -- submodule update --init --recursive
nix flake check            # build the interpreter and run the tests
nix run . -- -i lib foo.hs # run a program in the interpreter
nix develop                # a shell with the tools, for work by hand
```

The interpreter of the flake is built twice: once to count which way its
branches go while it runs the tests, and once more with those counts, which
makes it about 7% faster (`profile` in `nix/outputs.nix`).

The submodules come first, since the pin is in one of them. The apps
(`nix run .#NAME`) work on the checkout they are started in, where they
keep `build/`. A new file is seen by the flake once git tracks it
(`git add`).

## How it grows

```sh
nix run .#run-aihc -- build /path/to/foo.hs
```

AIHC itself is in `vendor/`, as submodules pinned to one commit each.

The interpreter runs AIHC's `main` until it meets something it does not
support and then stops with a line such as:

```text
module GHC.Clock not found
```

Implement that, add a small test for it, and run again.

`nix run .#survey` gives the whole picture instead of the first failure. It
prepares every definition AIHC could reach, without running anything, and
lists what is unsupported, most frequent first. Its first lines are the
measure of progress:

```text
modules loaded:        399
definitions prepared:  15401 of 15404
```

The order of the library work is in [docs/PLAN.md](docs/PLAN.md).

Work is done lazily, per top-level declaration. Loading a module lexes it and
records where each declaration is. A declaration is parsed, resolved and typed
the first time its value is needed. Code that AIHC never runs is never looked
at, so unused features in dependencies do not have to be implemented.

## Bootstrapping AIHC

```sh
nix build --option sandbox true .#bootstrap-stage0   # AIHC at -O 0
nix build --option sandbox true .#bootstrap-stage1   # AIHC at -O 1, all features
```

These build AIHC with AIHC in the interpreter, in Nix's sandbox, and leave
the compiler in `result/bin/aihc` and hsc2hs in `result/bin/hsc2hs`, with
the plan, times and logs of the run beside it (`nix/bootstrap.nix`). Nix on macOS sandboxes nothing unless it
is told to; on Linux it does by default.

- `bootstrap-sources` is the one step with the network: a fixed-output
  derivation that runs `scripts/fetch-sources.py`, which makes the plans
  and fetches every source they name. Its hash is written down in
  `nix/bootstrap.nix`. When Hackage gets a release that changes a plan,
  Nix stops with the new hash, which goes there.
- Each stage is an ordinary derivation built from those sources, the
  interpreter and the tools of the flake, without the network and nothing
  of the host.

`nix run .#bootstrap` does the same work in the checkout, for work on the
interpreter: it fetches the sources itself, keeps everything in
`build/bootstrap`, and a run that is started again goes on after the
packages that are done. `scripts/bootstrap.py` does the work:

- The packages are those of the plan that `scripts/plan.py` makes: AIHC's
  executable with every optional feature off, 55 packages. Nothing
  compiled makes it, and none is committed. The script reads the `.cabal`
  files of `vendor/aihc` and of Hackage (from AIHC's mirror,
  hackage.aihc.app) and chooses as AIHC's own planner does: newest
  version first, deprecated ones last, newest revision of each `.cabal`
  file. Where AIHC's PubGrub solver would back out of a choice, the script
  rules out the version it chose before and starts again. Any other
  conflict stops it. The plan records the SHA-256 of each of the 45
  Hackage packages' archive and `.cabal` file.
- A `.hsc` file goes through hsc2hs from Hackage, run in the interpreter
  too (`scripts/hsc2hs.sh`), after the C preprocessor has read its
  sources. No other source preprocessor is needed or used, so no program
  that GHC built takes part.
- hsc2hs is built as well, as an executable, by the same AIHC and from the
  same packages, beside AIHC itself (the line of kind `tool` that the
  script adds to the plan). unix needs hsc2hs and hsc2hs needs unix,
  through process, so an AIHC without an hsc2hs could not easily build
  one. It is in `build/bootstrap/hsc2hs`: `bin/hsc2hs` gives the
  executable in `libexec` its template, from `share/hsc2hs`, and can be
  named by `AIHC_HSC2HS`. Its `.cabal` file is Hackage's revision 5, which
  allows the base, containers and filepath of the plans.
- Each package is built by an AIHC of its own, without optimisation
  (`-O 0`), as soon as the packages it needs are done. `--jobs N` sets how
  many run at once; one can need 5 GB.
- A run that is started again goes on after the packages that are done.
  The logs are in `build/bootstrap/logs`.
- `nix run .#bootstrap-tui` shows how far a run has come and how
  long it has left, from the files the run writes and the times of an
  earlier run in `bootstrap/timings.tsv`. It can be started and quit at
  any time; `--once` prints the state once instead.

All of it is about 5.1 hours of processor time. With `--jobs 8` on an
Apple M4 Pro the run takes 3.8 hours, the longest chain of packages that
need each other, of which AIHC's own packages (aihc-resolve, aihc-tc
and aihc) are 2.5.
For AIHC 0.3.3, the compiler that came out was, byte for byte, the one
that the released AIHC 0.3.3 builds from the same plan, and so was every
file in the store on the way. Only the `.times` files of the build directories
differ. The released compiler must read the core libraries of
`vendor/aihc` for that, not the ones it carries, since their paths decide
the order of some stamps:

```sh
AIHC_CORE_LIBS_ROOT=$PWD/vendor/aihc \
  nix run .#bootstrap -- --runner path/to/aihc --out build/native
```

### AIHC with all its features

The compiler above has no Hackage support and no pretty output. It can
build the one that has them:

```sh
AIHC_CORE_LIBS_ROOT=$PWD/vendor/aihc \
  nix run .#bootstrap -- --full -O 1 --runner build/bootstrap/aihc --out build/full
```

`AIHC_CORE_LIBS_ROOT` tells the runner where the sources of AIHC's core
libraries are, since that compiler does not carry them.

- `--full` builds AIHC's executable with no feature turned off, 104
  packages, from the plan that `scripts/plan.py --full` makes.
- `-O LEVEL` sets the optimisation level of every package.
- Template Haskell splices run as native code
  (`--unsafe-disable-th-sandbox`), not in AIHC's WebAssembly sandbox. A
  compiler without Hackage support cannot build the sandbox's image. A
  splice then has all the access of the user who runs the build; its
  source is the one that the plan's hashes name.
- `nix run .#bootstrap-tui -- --full --out build/full` follows such
  a run.

The compiler that this gives can then build AIHC at `-O 2` with AIHC's own
`scripts/self-compile-stage.sh`, as AIHC's releases are built.

### Release executables

The executables of a release of this repository are built with the C
toolchain of AIHC's own release, from the nixpkgs that `vendor/aihc`
pins. The macOS one is built natively on a Mac
(`nix/release-toolchain.nix`). The Linux one is built on x86_64-linux
(`nix/release-linux.nix`), as AIHC's own release is: a cross compiler links
C libraries that Nix builds on the Mac, which are not the same files as
those of AIHC's release. On a Mac, the Linux builder of Determinate Nix
builds it, under Rosetta. Give that builder more than its default of one
CPU and 8 GiB, in `/etc/determinate/config.json`:

```json
{"builder": {"cpuCount": 10, "memoryBytes": 34359738368}}
```

```sh
nix build .#release-env-apple-arm64 -o build/toolchain/apple-arm64.sh   # or linux-amd64
```

builds the toolchain of a target, and a shell file that sets up its
environment when it is sourced:

- **apple-arm64:** Nix's clang with a static zlib.
- **linux-amd64:** a static musl clang with compiler-rt and LLVM's
  libunwind, and a static zlib, as a cross compiler. It makes the
  compiler and the Hackage cache of the Linux build, not the release
  executable.
- **Both:** lz4, llvm-ar and the wasm toolchain of Template Haskell, and
  Nix's CA certificates for Hackage.
- **linux-amd64** also has Node.js: a build for another system runs its
  splices in AIHC's WebAssembly engine.

hsc2hs is the other tool, and no GHC builds it: the compiler of `--full`
does, from Hackage. hsc2hs 0.68.10 is built with the interpreted hsc2hs of
the bootstrap, since packages under it need hsc2hs. The macOS release
executable builds it again for linux-amd64, for the Linux build. No
package of the release has a grammar for happy (only pretty-show, which
AIHC's tests need, does), so there is no happy: `AIHC_HAPPY` is
`scripts/missing-tool.sh`, which stops a build that wants one. AIHC 0.3.6
cannot build happy-lib 2.1.7, whose sublibraries import a module that
another of them reexports.

```sh
scripts/release-builds.sh build/stage1/bin/aihc build/release
```

does every step on a Mac, from the compiler of `nix build
.#bootstrap-stage1`. The builds of steps 1 to 5 are not sandboxed: AIHC
fetches their sources from Hackage.

1. It builds the toolchains, and hsc2hs, in `hsc2hs-apple-arm64`. AIHC
   finds it through `AIHC_HSC2HS`: its `bin/hsc2hs` is
   `scripts/hsc2hs-wrapper.sh`, which sets its data directory
   (`hsc2hs_datadir`) to the template in `share/hsc2hs`.
2. It builds AIHC at `-O 2` for apple-arm64 with AIHC's own
   `scripts/self-compile-stage.sh --embed-core-libs`, in a copy of
   `vendor/aihc` (the script must not run in the submodule itself).
3. The executable of that build builds macOS once more. The output must be
   the same byte for byte.
4. That executable builds hsc2hs for linux-amd64, in
   `hsc2hs-linux-amd64`.
5. It builds AIHC for linux-amd64 with a cross compiler. This compiler,
   and the cache in which AIHC keeps each Hackage package and answer that
   the build needed, are the inputs of step 6.
6. On x86_64-linux, in the Nix sandbox and without the network, the
   compiler of step 5 builds AIHC at `-O 2` (`aihc build --offline`), and
   the executable of that build builds it once more. The two must be the
   same byte for byte.
7. It runs the checks of AIHC's release workflow:
   - no build path in the executables;
   - the macOS one loads only libraries of macOS and needs macOS 12;
   - the Linux one is static;
   - these three hold for the two hsc2hs executables too;
   - the macOS one builds and runs an example.
8. Each executable must be the same byte for byte as the one of AIHC's
   own release of the same version, from GitHub.

Each build on the Mac runs in an environment that has nothing of the host: `env -i`
with `HOME`, the Nix paths of the dev shell, and the shell file of the
target. The dev shell's compiler and linker flags (`NIX_CFLAGS_COMPILE`,
`NIX_LDFLAGS`) would otherwise reach the release's clang.
`XDG_CONFIG_HOME` is an empty directory of the output, so that the
settings of the user's build cache (`~/.config/aihc/cache.toml`), such as
a remote store, take no part.

```sh
nix run .#package-release -- --out build/dist \
  --hsc2hs apple-arm64=build/release/hsc2hs-apple-arm64 \
  --hsc2hs linux-amd64=build/release/hsc2hs-linux-amd64 \
  apple-arm64=build/release/aihc-macos-a linux-amd64=build/release/aihc-linux
```

compresses each executable with gzip, as AIHC's own releases do
(`aihc-VERSION-TARGET.gz`, not a tar archive), and writes `SHA256SUMS`.
hsc2hs needs its template, so each of its directories is a tar archive,
`hsc2hs-0.68.10-TARGET.tar.gz`, of `bin/hsc2hs`, `libexec/hsc2hs` and
`share/hsc2hs` (the template and hsc2hs's licence) in
`hsc2hs-0.68.10-TARGET`. Unpacked anywhere, `bin/hsc2hs` can be named by
`AIHC_HSC2HS`. The files depend only on the executables: gzip stores no
name or time, and tar no time, owner or order of its own.

## Type classes without dictionaries

Types are passed at run time. The type pass (`src/infer.c`) does not look for
type errors, since a real compiler has already accepted the program. It finds
out at which types polymorphic things are used and writes that into the
program:

- a use of `f :: forall a. ...` becomes `f @a`, with the type as an ordinary
  argument;
- the definition of `f` becomes a function of its type variables;
- a use of a class method carries the type the class is used at.

At run time a method call matches that type against the heads of the class's
instances (`src/instances.c`). Constraints, instance contexts and superclasses
are therefore never looked at.

## Layout

| File | Purpose |
| --- | --- |
| `src/lexer.c` | Source text to tokens |
| `src/module.c` | Finds modules, splits them into declarations, looks up names |
| `src/parse.c` | Tokens of one declaration to an `Expr` |
| `src/resolve.c` | Replaces names by pointers to what they refer to; operator precedence |
| `src/types.c` | Types, the type parser, and type schemes |
| `src/infer.c` | Type inference; makes type arguments explicit |
| `src/instances.c` | Finds the instance for a method call at run time |
| `src/derive.c` | The methods of instances that come from `deriving` |
| `src/numbers.c` | Arithmetic for every built-in number type |
| `src/integer.c` | `Integer` beyond a C `long` |
| `src/bytes.c` | `ByteString`, and reading and writing files |
| `src/files.c` | File handles |
| `src/sha256.c`, `src/md5.c` | SHA-256 and MD5 |
| `src/unicode.c` | What `Data.Char` knows, from a table made with GHC |
| `src/posix.c` | Everything that needs POSIX: directories, running programs |
| `src/elaborate.c` | The pipeline for one declaration; new passes are added here |
| `src/compile.c` | Turns a declaration into code for the machine: variables become slots, patterns become tests |
| `src/eval.c` | The evaluator: a machine with an explicit stack that runs that code |
| `src/gc.c` | Memory for what the program makes, freed when nothing refers to it |
| `src/builtins.c` | C functions reachable through `foreign import prim` |
| `src/survey.c` | Survey mode: what is unsupported, without running |
| `lib/TopHandler.hs` | What runs `main` and handles exceptions it does not catch |
| `lib/` | The interpreter's own base library, in Haskell, and small replacements for third-party packages (`lib/Options/Applicative.hs`) |
| `glue/` | What Cabal would generate for AIHC (`Paths_aihc`) |
| `vendor/` | AIHC and its libraries `aihc-parser`, `aihc-cpp` and `aihc-cabal-syntax`: submodules, each pinned to a commit |
| `scripts/run-aihc.sh` | Runs AIHC in the interpreter |
| `scripts/bootstrap.py` | Builds AIHC with it |
| `nix/bootstrap.nix` | The bootstrap in the sandbox: its sources and its stages |
| `scripts/fetch-sources.py` | Makes the plans and fetches their sources |
| `scripts/plan.py` | Makes the plan: the packages AIHC is made of, in the order they are built, with the hashes of their sources |
| `flake.nix`, `nix/outputs.nix` | The interpreter, its tests, the apps and the shells |
| `nix/pkgs.nix` | The nixpkgs that AIHC pins |
| `nix/release-toolchain.nix` | The C toolchain of the release executables |
| `tests/` | `NAME.hs` with the expected output in `NAME.stdout` |

## Tests

```sh
nix flake check
```

builds the interpreter with clang and with GCC and runs the tests with
each, once more with a garbage collection after every 100 kB that is
allocated (`tests-gc`), and runs the linters (`lint`).

Write the expected output with GHC, so that the interpreter is always compared
against a real compiler. The `ghc` shell has the pinned one:

```sh
nix develop .#ghc
runghc --ghc-arg=-package-env --ghc-arg=- tests/NAME.hs > tests/NAME.stdout
```

A test that imports modules of its own keeps them in `tests/lib`, which
`runghc` is told about with `--ghc-arg=-itests/lib`.

A test of a package that GHC does not ship says at its top how its expected
output was made. `tests/megaparsec.hs` and `tests/prettyprinter.hs` run
against the source of those packages;
`tests/monoidmap.hs`, `tests/async.hs`, `tests/vectors.hs` and
`tests/ccall.hs` were checked by hand, and `tests/sha256.hs` against `shasum`.

## Licence

Public domain, under the [Unlicense](LICENSE), except for the files that
are derived from other packages. Each of those says so at its top and stays
under the licence of its package:

- `lib/Data/Graph.hs`: [containers](licenses/containers.txt).
- `lib/Text/Megaparsec.hs` and `lib/Text/Megaparsec/`:
  [megaparsec](licenses/megaparsec.txt).
- `lib/Control/Monad/Combinators.hs`:
  [parser-combinators](licenses/parser-combinators.txt).
- `lib/Prettyprinter/Internal.hs`: [prettyprinter](licenses/prettyprinter.txt).
