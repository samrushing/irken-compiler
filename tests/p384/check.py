# Compare include/p384 against the python `ecdsa` package (pip install ecdsa).
#
#   cc -O2 -I include/p384 -o /tmp/p384kat tests/p384/kat.c include/p384/p384_ec.c
#   python3 tests/p384/check.py /tmp/p384kat 500
#
# Checks the RFC 6979 A.2.6 vector, edge-case scalars and nonces, hashes
# at or above n (reduced mod n), random signatures and public keys, and
# ECDH: random agreements, and points that must be refused.

import sys, random, subprocess
from ecdsa import NIST384p

G = NIST384p.generator
n = G.order()
p = NIST384p.curve.p()
exe = sys.argv[1]
N = int(sys.argv[2]) if len(sys.argv) > 2 else 200
rnd = random.Random(1234)

def h48 (x):
    return '%096x' % x

cases = []
# RFC 6979 A.2.6, SHA-384, message "sample"
cases.append ((
    'sign',
    0x6B9D3DAD2E1B8C1C05B19875B6659F4DE23C3B667BF297BA9AA47740787137D896D5724E4C70A825F872C9EA60D2EDF5,
    0x94ED910D1A099DAD3254E9242AE85ABDE4BA15168EAF0CA87A555FD56D10FBCA2907E3E83BA95368623B8C4686915CF9,
    0x9a9083505bc92276aec4be312696ef7bf3bf603f4bbd381196a029f340585312313bca4a9b5b890efee42c77b1ee25fe,
))
edge = [1, 2, 3, n-1, n-2, n-3, 1 << 383]
# hashes >= n: ECDSA uses h mod n.
for h in (n, n + 1, (1 << 384) - 1):
    cases.append (('sign', rnd.randrange (1, n), rnd.randrange (1, n), h))
for i in range (N):
    sk = rnd.randrange (1, n)
    k = rnd.randrange (1, n)
    h = rnd.randrange (0, 1 << 384)
    if i < len(edge):
        k = edge[i]
    elif i < 2 * len(edge):
        sk = edge[i - len(edge)]
    cases.append (('sign', sk, k, h))
for i in range (N):
    cases.append (('pub', edge[i] if i < len(edge) else rnd.randrange (1, n)))
for i in range (N // 4):
    Q = G * rnd.randrange (1, n)
    cases.append (('ecdh', rnd.randrange (1, n), Q.x(), Q.y()))
# points that must be refused: off the curve, x = p, y = p.
Q = G * 12345
cases.append (('ecdh', 7, Q.x(), (Q.y() + 1) % p))
cases.append (('ecdh', 7, p, Q.y()))
cases.append (('ecdh', 7, Q.x(), p))

def fmt (c):
    if c[0] == 'pub':
        return 'pub %s\n' % (h48(c[1]),)
    return '%s %s %s %s\n' % (c[0], h48(c[1]), h48(c[2]), h48(c[3]))

def expect (c):
    if c[0] == 'sign':
        _, sk, k, h = c
        r = (G * k).x() % n
        s = pow (k, -1, n) * (h + r * sk) % n
        return '%s %s' % (h48(r), h48(s))
    elif c[0] == 'pub':
        P = G * c[1]
        return '%s %s' % (h48(P.x()), h48(P.y()))
    else:
        _, sk, x, y = c
        if x >= p or y >= p or (y*y - (x*x*x - 3*x + NIST384p.curve.b())) % p != 0:
            return 'refused'
        from ecdsa.ellipticcurve import Point
        return h48 ((Point (NIST384p.curve, x, y) * sk).x())

inp = ''.join (fmt (c) for c in cases)
out = subprocess.run ([exe], input=inp, capture_output=True, text=True).stdout.split ('\n')
bad = 0
for c, line in zip (cases, out):
    exp = expect (c)
    if line != exp:
        bad += 1
        if bad <= 5:
            print ('MISMATCH', c[0], [hex(x) for x in c[1:]], '\n got', line, '\n exp', exp)
print ('%d cases, %d mismatches' % (len(cases), bad))
sys.exit (1 if bad else 0)
