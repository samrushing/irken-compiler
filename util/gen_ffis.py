#!/usr/bin/env python3
# -*- Mode: Python -*-

# generate FFI interfaces (ffi/<name>_ffi.scm) for this platform, with a
#   native genffi.
#
#   python3 util/gen_ffis.py                 # the platform-dependent set
#   python3 util/gen_ffis.py sodium decaf    # these (names or ffi/*.ffi)
#   python3 util/gen_ffis.py --build ...     # (re)build genffi first
#
# run from the top of the tree.  genffi (ffi/gen/genffi) is built if it
#   isn't there, with self/irken or self/compile.  util/bootstrap.py and
#   util/bootstrap2.py use this module (build_genffi, gen_ffis).
#
# The asm backends take struct sizes, field offsets and constants from
#   ffi/*_ffi.scm (the C backend gets them from the real headers), so
#   these must match the build machine.  The committed copies may come
#   from another platform: e.g. macOS `struct kevent` is 32 bytes but
#   64 on FreeBSD 12+, which corrupts the heap in doom's poller.
# posix is always generated (it's not committed).  An interface whose
#   headers or library aren't installed here (kqueue on Linux, epoll
#   elsewhere) is left as-is.
# dl, p256_ecdsa and p384_ecdsa need nothing outside the tree but
#   dlfcn.h, so they're generated here too (see ffi/README.md).

import os
import platform
import subprocess
import sys

# what the bootstrap generates.
PLATFORM_FFIS = ['posix', 'socket', 'kqueue', 'epoll', 'sodium', 'zlib', 'dl', 'p256_ecdsa', 'p384_ecdsa', 'sodium_mlkem']
# the bootstrap fails without these.
REQUIRED = ('posix',)

GENFFI = 'ffi/gen/genffi'

class GenFFIFailed (Exception):
    pass

windows = platform.uname()[0] == 'Windows'

def tweak (s):
    return s.replace ('/', '\\') if windows else s

def build_genffi (compiler):
    "compile genffi natively with <compiler> (a path to an Irken compiler)."
    cmd = 'IRKENLIB=. %s ffi/gen/genffi.scm -q' % (compiler,)
    print (cmd)
    if 0 != os.system (tweak (cmd)):
        raise GenFFIFailed (cmd)

def ffi_name (arg):
    "'sodium', 'sodium.ffi' or 'ffi/sodium.ffi' -> 'sodium'"
    base = os.path.basename (arg)
    return base[:-4] if base.endswith ('.ffi') else base

def _start (name):
    path = 'ffi/%s_ffi.scm' % (name,)
    saved = None
    if os.path.isfile (path):
        saved = open (path, 'rb').read()
    env = dict (os.environ, IRKENLIB='.')
    log = 'ffi/%s_genffi.log' % (name,)
    p = subprocess.Popen (
        [tweak (GENFFI), '-gen', 'ffi/%s.ffi' % (name,)], env=env,
        stdout=open (log, 'w'), stderr=subprocess.STDOUT
    )
    return (name, path, saved, p, log)

def gen_ffis (names=None, jobs=6, required=REQUIRED):
    """generate ffi/<name>_ffi.scm for each name (default: PLATFORM_FFIS),
    up to <jobs> at once.  one that fails keeps its old file, if it had
    one, and its log.  returns the names that failed; raises GenFFIFailed
    if a <required> one did."""
    names = list (PLATFORM_FFIS if names is None else names)
    for name in names:
        if not os.path.isfile ('ffi/%s.ffi' % (name,)):
            raise GenFFIFailed ('no such interface: ffi/%s.ffi' % (name,))
    jobs = max (1, jobs)
    results = {}
    todo = names[:]
    while todo:
        batch, todo = todo[:jobs], todo[jobs:]
        for name, path, saved, p, log in [_start (name) for name in batch]:
            results[name] = (path, saved, p.wait(), log)
    failed = []
    for name in names:
        path, saved, rc, log = results[name]
        if 0 == rc:
            print ('  %s: generated' % (name,))
            os.remove (log)
        else:
            if saved is not None:
                open (path, 'wb').write (saved)
            print ('  %s: skipped (genffi failed; missing headers?  see %s)' % (name, log))
            failed.append (name)
            if name in required:
                print (open (log).read())
                raise GenFFIFailed ('genffi -gen ffi/%s.ffi' % (name,))
    return failed

def main ():
    import argparse
    ap = argparse.ArgumentParser (description='generate FFI interfaces with genffi')
    ap.add_argument ('names', nargs='*', help='interfaces (sodium, or ffi/sodium.ffi); default: the platform set')
    ap.add_argument ('-j', '--jobs', type=int, default=os.cpu_count() or 2)
    ap.add_argument ('--build', action='store_true', help='rebuild genffi first')
    ap.add_argument ('--compiler', help='compiler to build genffi with (default: self/irken, else self/compile)')
    args = ap.parse_args()
    if not os.path.isdir ('ffi/gen'):
        sys.exit ('run this from the top of the source tree')
    try:
        if args.build or not os.path.isfile (tweak (GENFFI)):
            compiler = args.compiler or next (
                (c for c in ('self/irken', 'self/compile') if os.path.isfile (tweak (c))), None)
            if compiler is None:
                sys.exit ('no compiler to build genffi with: run a bootstrap first')
            build_genffi (compiler)
        names = [ffi_name (a) for a in args.names] or None
        failed = gen_ffis (names, jobs=args.jobs, required=() if names else REQUIRED)
    except GenFFIFailed as e:
        sys.exit ('failed: %s' % (e,))
    sys.exit (1 if failed and names else 0)

if __name__ == '__main__':
    main()
