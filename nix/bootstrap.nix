# The bootstrap as derivations: the sources, fetched once in a fixed-output
# derivation, and each stage built from them in the sandbox, without the
# network.
#
#   sources  scripts/fetch-sources.py: the plans and every source they name
#   stage0   the interpreter builds AIHC at -O 0, without Hackage support
#   stage1   stage 0 builds AIHC at -O 1 with all its features
#
# On macOS, Nix does not sandbox builds unless it is told to:
# nix build --option sandbox true .#bootstrap-stage1
{
  pkgs,
  interpreter,
  tools,
  exports,
  # How many packages are built at once; one can need 5 GB.
  jobs ? 8,
}: let
  inherit (pkgs) lib;

  # The repository's files that a bootstrap reads, and no others: a change
  # to any of them builds every stage again.
  repository = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../scripts/plan.py
      ../scripts/fetch-sources.py
      ../scripts/bootstrap.py
      ../scripts/run-aihc.sh
      ../scripts/hsc2hs.sh
      ../scripts/hsc2hs-wrapper.sh
      ../scripts/missing-tool.sh
      ../lib
      ../glue
      ../vendor
    ];
  };

  # The hash of the sources. AIHC's mirror of Hackage answers for Hackage
  # as it is now, so a new release there changes the plans: Nix then
  # reports the new hash, which goes here.
  sourcesHash = "sha256-NSJhC0FtbczBuZSyeKyqReQtwW+RT1+FJobqYyWLjis=";

  # A fixed-output derivation is fetched again only when its name or hash
  # changes. Its name carries the hash of the files that make the plans,
  # so that a change to them is not met with sources fetched before.
  inputs = builtins.unsafeDiscardStringContext (builtins.baseNameOf repository);

  sources =
    pkgs.runCommand "aihc-bootstrap-sources-${builtins.substring 0 12 inputs}" {
      nativeBuildInputs = [pkgs.python3];
      outputHashMode = "recursive";
      outputHashAlgo = "sha256";
      outputHash = sourcesHash;
    } ''
      # In a fixed-output derivation, Nix names no CA certificates in
      # NIX_SSL_CERT_FILE, which the OpenSSL of nixpkgs reads first.
      export NIX_SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
      export SSL_CERT_FILE=$NIX_SSL_CERT_FILE
      cd ${repository}
      python3 scripts/fetch-sources.py $out
    '';

  # A stage: scripts/bootstrap.py in a writable copy of the repository. The
  # output has the compiler in bin/aihc, hsc2hs in bin/hsc2hs (which runs
  # libexec/hsc2hs with the template in share/hsc2hs), and the plan, the
  # times and the logs of the run.
  stage = name: flags: setup:
    pkgs.runCommand "aihc-bootstrap-${name}" {nativeBuildInputs = tools;} ''
      ${exports}
      export HOME=$TMPDIR
      export AIHC_INTERPRETER=${lib.getExe interpreter}
      cp -r ${repository} src
      chmod -R u+w src
      cd src
      patchShebangs scripts >/dev/null
      ${setup}
      if ! python3 scripts/bootstrap.py --sources ${sources} --out $TMPDIR/out \
          --jobs ${toString jobs} ${flags}; then
        for log in $(awk -F '\t' '$2 == "failed" {print $1}' $TMPDIR/out/results.tsv); do
          echo "== $log"
          tail -n 40 "$TMPDIR/out/logs/$log.log"
        done
        exit 1
      fi
      mkdir -p $out/bin
      cp $TMPDIR/out/aihc $out/bin/aihc
      cp -R $TMPDIR/out/hsc2hs/. $out/
      cp $TMPDIR/out/plan.tsv $TMPDIR/out/results.tsv $out/
      cp -r $TMPDIR/out/logs $out/logs
    '';

  stage0 = stage "stage0" "" "";
  # The runner reads the core libraries of vendor/aihc, since it does not
  # carry them.
  #
  # The build directory of a package that is done is removed, once a
  # minute: what the packages after it need is in the store of the run, and
  # the build directories of all 104 packages at -O 1 are tens of
  # gigabytes.
  stage1 =
    stage "stage1" "--full -O 1 --runner ${stage0}/bin/aihc"
    ''
      export AIHC_CORE_LIBS_ROOT=$PWD/vendor/aihc
      (
        while sleep 60; do
          awk -F '\t' '$2 == "done" {print $1}' $TMPDIR/out/results.tsv 2>/dev/null |
            while read -r name; do
              rm -rf "$TMPDIR/out/target-$name"
            done
        done
      ) >/dev/null 2>&1 &
      trap "kill $!" EXIT
    '';
in {
  inherit sources stage0 stage1;
}
