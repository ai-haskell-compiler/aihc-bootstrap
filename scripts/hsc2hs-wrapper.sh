#!/bin/sh
# hsc2hs 0.68.10, built by AIHC, with its template. This is bin/hsc2hs of a
# directory that has the executable in libexec/hsc2hs and the template in
# share/hsc2hs: the Paths_hsc2hs of AIHC names a directory under
# /usr/local, so hsc2hs_datadir tells hsc2hs where its template is. The
# directory can be moved anywhere.
here=$(cd "$(dirname "$0")/.." && pwd)
hsc2hs_datadir=$here/share/hsc2hs
export hsc2hs_datadir
exec "$here/libexec/hsc2hs" "$@"
