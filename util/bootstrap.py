# -*- Mode: Python -*-

# bootstrap the compiler.

import os
import platform

def getenv_or (name, default):
    v = os.getenv (name)
    if v is not None:
        return v
    else:
        return default

# clang if there is one, otherwise the system's cc (gcc on most Linux).
import shutil
gcc = getenv_or ('CC', 'clang' if shutil.which ('clang') else 'cc')
# (genffi, run below, also compiles C: make sure it uses the same compiler.)
os.environ['CC'] = gcc
default_cflags = '-std=c99 -O3 -I./include'

plat = os.uname()

if plat[4] in ('x86_64', 'amd64', 'x86'):
    # on intel hardware we want to free up a register.
    # NOTE: if you add this flag on an m1/m2 mac, it will
    #   silently change the default target to x86_64!
    default_cflags += ' -fomit-frame-pointer'

cflags = getenv_or ('CFLAGS', default_cflags)

class CommandFailed (Exception):
    pass

windows = platform.uname()[0] == 'Windows'

# this is frustrating, I could have sworn win32 would take either
# forward or backslash...
def tweak (s):
    if windows:
        return s.replace ('/', '\\')
    else:
        return s

def system (cmd):
    if windows:
        cmd = tweak (cmd)
    print (cmd)
    if 0 != os.system (cmd):
        raise CommandFailed (cmd)

def move (p0, p1):
    if windows:
        system ('move %s %s' % (p0, p1))
    else:
        system ('mv %s %s' % (p0, p1))

def copy (p0, p1):
    if windows:
        system ('copy %s %s' % (p0, p1))
    else:
        system ('cp %s %s' % (p0, p1))

def unlink (p):
    try:
        os.unlink (tweak (p))
    except OSError:
        pass

class WorkInDir(object):
    def __init__ (self, path):
        self.orig = os.getcwd()
        self.path = path
    def __enter__ (self):
        os.chdir (self.path)
    def __exit__ (self, *args):
        os.chdir (self.orig)

def sys_in_dir (where, what):
    with WorkInDir (where):
        system (what)

try:
    import target
    llvm_triple = target.get_triple()
except:
    print ("Failed to get target triple for LLVM backend...")
    llvm_triple = ''

open ('self/flags.scm', 'w').write (
"""
(define CC "%s")
(define CFLAGS "%s")
(define LLVM_TRIPLE "%s")
""" % (gcc, cflags, llvm_triple))

print ('copying the bootstrap compiler')
copy ('self/bootstrap.byc', 'self/compile.byc')

print ('building VM')
# system ('make vm')
exec(open('util/build_vm.py').read())

print ('compiling stage0 binary (with vm)...')
system ('IRKENLIB=. vm/irkvm self/compile.byc self/compile.scm -q')

print ('compiling stage1 binary (with stage0):')
system ('IRKENLIB=. self/compile self/compile.scm -q')
move ('self/compile.c', 'self/compile.1.c')

print ('compiling stage2 binary (with stage1):')
system ('IRKENLIB=. self/compile self/compile.scm -q')
move ('self/compile.c', 'self/compile.2.c')

def diff (p0, p1):
    import os
    p0, p1 = tweak (p0), tweak (p1)
    if os.stat(p0).st_size == os.stat(p1).st_size:
        f0 = open (p0, 'r')
        f1 = open (p1, 'r')
        while 1:
            b0 = f0.read (32700)
            b1 = f1.read (32700)
            if b0 != b1:
                return False
            if not b0:
                break
        return True

# file comparison on windows?  duh, should just do it in python.
samesame = diff ('self/compile.1.c', 'self/compile.2.c')
if samesame:
    print ('stage1 and stage2 identical, party on wayne!')
    print ('consider running "python util/install.py" now')
else:
    print ('stage1 and stage2 output differs')

unlink ('self/compile.1.c')
move ('self/compile.2.c', 'self/compile.c')

# the compiler needs only the libc & stdio interfaces (see lib/base.scm),
#   so this platform's posix (etc) interfaces can wait until now.
import time
t_start = time.time()
def step (msg):
    print ('[%5.1fs] %s' % (time.time() - t_start, msg))
compiler = 'self/compile'
import gen_ffis
step ('compiling genffi (native)...')
gen_ffis.build_genffi (compiler)
step ('generating platform-dependent FFI interfaces...')
gen_ffis.gen_ffis (jobs=6)
