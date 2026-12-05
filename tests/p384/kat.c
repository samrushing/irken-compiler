// -*- Mode: C -*-
//
// Known-answer driver for include/p384.  Reads lines from stdin:
//   sign <sk> <k> <h>      -> prints "<r> <s>"
//   pub <sk>               -> prints "<x> <y>"
//   ecdh <sk> <px> <py>    -> prints "<x>", or "refused"
// all values are 48-byte big-endian hex.  See check.py.
//
// build: cc -O2 -I include/p384 -o /tmp/p384kat tests/p384/kat.c include/p384/p384_ec.c

#include <stdio.h>
#include <string.h>
#include <stdint.h>
#include "p384_ec.h"

#define N 48

static void unhex (uint8_t *out, const char *s) {
  for (int i = 0; i < N; i++) { unsigned v; sscanf (s + 2 * i, "%2x", &v); out[i] = v; }
}

static void phex (const uint8_t *b) {
  for (int i = 0; i < N; i++) printf ("%02x", b[i]);
}

int main (void) {
  char a[120], b[120], c[120], op[8];
  while (scanf ("%7s", op) == 1) {
    if (!strcmp (op, "sign")) {
      scanf ("%119s %119s %119s", a, b, c);
      uint8_t sk[N], k[N], h[N], r[N], s[N];
      unhex (sk, a); unhex (k, b); unhex (h, c);
      p384_ecdsa_sign (r, s, sk, k, h);
      phex (r); printf (" "); phex (s); printf ("\n");
    } else if (!strcmp (op, "pub")) {
      scanf ("%119s", a);
      uint8_t sk[N], x[N], y[N];
      unhex (sk, a);
      p384_public_key (x, y, sk);
      phex (x); printf (" "); phex (y); printf ("\n");
    } else if (!strcmp (op, "ecdh")) {
      scanf ("%119s %119s %119s", a, b, c);
      uint8_t sk[N], px[N], py[N], x[N];
      unhex (sk, a); unhex (px, b); unhex (py, c);
      if (p384_ecdh (x, sk, px, py) == 0) {
        phex (x); printf ("\n");
      } else {
        printf ("refused\n");
      }
    }
    fflush (stdout);
  }
  return 0;
}
