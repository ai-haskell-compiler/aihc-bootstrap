#!/usr/bin/env python3
"""Turns the output of `aihc plan` into a plan for scripts/bootstrap.py.

usage: plan-tsv.py AIHC-DIR < aihc-plan-output > plan.tsv

`aihc plan` prints a package a line: name, version, source and the
packages it needs. The source is core, hackage:REVISION or local:PATH.
A line of the plan adds the SHA-256 of the package's archive and of its
.cabal file, which are fetched from Hackage here, and gives a local
package's directory under vendor/aihc. AIHC-DIR is the checkout of AIHC
that `aihc plan` ran in, so that its local paths can be found."""
import hashlib
import os
import sys
import urllib.request

HACKAGE = 'https://hackage.haskell.org/package/'


def sha256(url):
    with urllib.request.urlopen(url) as response:
        return hashlib.sha256(response.read()).hexdigest()


aihc = os.path.realpath(sys.argv[1])
for line in sys.stdin:
    name, version, source, needs = line.rstrip('\n').split('\t')
    needs = '' if needs == '-' else needs
    kind, _, where = source.partition(':')
    archive = cabal = ''
    if kind == 'hackage':
        release = name + '-' + version
        archive = sha256(HACKAGE + release + '/' + release + '.tar.gz')
        cabal = sha256(HACKAGE + release + '/revision/' + where + '.cabal')
    elif kind == 'local':
        path = os.path.realpath(os.path.join(aihc, where))
        where = 'vendor/aihc/' + os.path.relpath(path, aihc)
    print('\t'.join([name, version, kind, where, archive, cabal, needs]), flush=True)
