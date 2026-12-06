#!/usr/bin/env python3
"""Makes the plans of a bootstrap and fetches every source they name: the
only step of a bootstrap that uses the network.

usage: fetch-sources.py OUT

OUT gets:

- plan.tsv and plan-full.tsv: the plans of scripts/plan.py, for AIHC with
  its optional features off and on;
- packages/NAME-VERSION: each Hackage package of either plan, unpacked,
  with the revision of its .cabal file that the plan names;
- tools/hsc2hs-VERSION: the hsc2hs of Hackage that the bootstrap runs in
  the interpreter, checked against the SHA-256 below.

Everything here is a source file. In the flake, OUT is a fixed-output
derivation (nix/bootstrap.nix): its hash is written down, so every build
after it runs on exactly these sources, without the network."""
import hashlib
import io
import os
import shutil
import sys
import tarfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import plan  # noqa: E402

# hsc2hs from Hackage: the release, and the SHA-256 of its archive.
HSC2HS = ('hsc2hs-0.68.10', '6f4e34d788fe2ca7091ee0a10307ee8a7c060a1ba890f2bffad16a7d4d5cef76')


def unpack(data, release, target):
    """Unpacks an archive whose files are all in the directory RELEASE into
    TARGET."""
    with tarfile.open(fileobj=io.BytesIO(data)) as tar:
        for member in tar.getmembers():
            if not (member.name + '/').startswith(release + '/') or '..' in member.name.split('/'):
                sys.exit('%s has a file outside %s' % (release, release))
            if not (member.isfile() or member.isdir()):
                sys.exit('%s has a file that is neither a file nor a directory' % release)
        scratch = target + '.part'
        shutil.rmtree(scratch, ignore_errors=True)
        os.makedirs(scratch)
        tar.extractall(scratch)
    os.rename(scratch + '/' + release, target)
    os.rmdir(scratch)


def main():
    out = os.path.abspath(sys.argv[1])
    os.makedirs(out + '/packages', exist_ok=True)
    os.makedirs(out + '/tools', exist_ok=True)
    hackage = plan.Hackage()
    for full, name in ((False, 'plan.tsv'), (True, 'plan-full.tsv')):
        print('making ' + name, flush=True)
        rows = plan.make_plan(full, hackage)
        with open(out + '/' + name, 'w') as file:
            for row in rows:
                file.write('\t'.join(row) + '\n')
        for row in rows:
            if row[2] != 'hackage':
                continue
            release = row[0] + '-' + row[1]
            target = out + '/packages/' + release
            if os.path.isdir(target):
                continue
            print('unpacking ' + release, flush=True)
            unpack(hackage.archives[release], release, target)
            with open(target + '/' + row[0] + '.cabal', 'wb') as file:
                file.write(hackage.cabal_files[release])
    release, sha256 = HSC2HS
    data = plan.get(plan.HACKAGE + release + '/' + release + '.tar.gz')
    if data is None or hashlib.sha256(data).hexdigest() != sha256:
        sys.exit('%s is not the archive it should be' % release)
    unpack(data, release, out + '/tools/' + release)


if __name__ == '__main__':
    main()
