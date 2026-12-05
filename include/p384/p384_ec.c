// -*- Mode: C -*-

//
// ECDSA signing and ECDH on secp384r1, using field-element code generated
//  by fiat-crypto.  This is include/p256/p256_ec.c with six limbs instead
//  of four: see include/p256/README.md for the design, and README.md here
//  for what differs.
//

#include <stddef.h>
#include <stdint.h>
#include <inttypes.h>

// generated with fiat-crypto's `fiat_crypto word-by-word-montgomery`
//  [see the files for the exact invocations]
#include "p384_64.c"
#include "n384_64.c"

#define LIMBS 6
#define BYTES 48

// six uint64_t limbs, LITTLE endian.
typedef fiat_p384_montgomery_domain_field_element fe;
// elliptic curve point in homogeneous coordinates. [i.e. (X : Y : Z) form]
typedef fe ecph[3];

#define FE_ADD fiat_p384_add
#define FE_SUB fiat_p384_sub
#define FE_MUL fiat_p384_mul

// these are in the montgomery domain (R = 2^384), limbs in little-endian
//  order.  see irken-compiler/demo/ec/redc.scm
static const fe c_a  = {0x00000003fffffffc, 0xfffffffc00000000, 0xfffffffffffffffb, 0xffffffffffffffff, 0xffffffffffffffff, 0xffffffffffffffff}; // a = -3
static const fe c_b3 = {0x18349952d7c38966, 0xe57d098b6ee498c4, 0x67d661d14b60068e, 0xa9a5e3cbbdbaa0a7, 0x228165dc5d0661be, 0x671833e220ef3fed}; // b * 3

// the point at infinity, homogeneous coords, montgomery domain.
static const ecph p_inf = {
  {0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000}, // (0
  {0xffffffff00000001, 0x00000000ffffffff, 0x0000000000000001, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000}, // :1
  {0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000}  // :0)
};

// the generator, homogeneous coords, montgomery domain.
static const ecph p_g = {
  {0x3dd0756649c0b528, 0x20e378e2a0d6ce38, 0x879c3afc541b4d6e, 0x6454868459a30eff, 0x812ff723614ede2b, 0x4d3aadc2299e1513}, // g.x
  {0x23043dad4b03a4fe, 0xa1bfa8bf7bb4a9ac, 0x8bade7562e83b050, 0xc6c3521968f4ffd9, 0xdd8002263969a840, 0x2b78abc25a15c5e9}, // g.y
  {0xffffffff00000001, 0x00000000ffffffff, 0x0000000000000001, 0x0000000000000000, 0x0000000000000000, 0x0000000000000000}  // 1
};

// the group order n, NOT montgomery form, little-endian.
static const fe c_n_raw = {0xecec196accc52973, 0x581a0db248b0a77a, 0xc7634d81f4372ddf, 0xffffffffffffffff, 0xffffffffffffffff, 0xffffffffffffffff};

// copy a field element
static void
fe_copy (fe out1, const fe arg1)
{
  for (size_t i = 0; i < LIMBS; i++) {
    out1[i] = arg1[i];
  }
}

// copy a curve point
static void
ecph_copy (ecph out1, const ecph arg1)
{
  for (size_t i = 0; i < 3; i++) {
    fe_copy (out1[i], arg1[i]);
  }
}

// from montgomery
static void
p384_fm (fe out, const fe arg)
{
  fe one = {1,0,0,0,0,0};
  fiat_p384_mul (out, arg, one);
}

// to montgomery
static void
p384_tm (fe out, const fe arg)
{
  // R^2 mod p
  fe r2n = {0xfffffffe00000001, 0x0000000200000000, 0xfffffffe00000000, 0x0000000200000000, 0x0000000000000001, 0x0000000000000000};
  fiat_p384_mul (out, arg, r2n);
}

// from montgomery
static void
n384_fm (fe out, const fe arg)
{
  fe one = {1,0,0,0,0,0};
  fiat_n384_mul (out, arg, one);
}

// to montgomery
static void
n384_tm (fe out, const fe arg)
{
  // R^2 mod n
  fe r2n = {0x2d319b2419b409a9, 0xff3d81e5df1aa419, 0xbc3e483afcb82947, 0xd40d49174aab1cc5, 0x3fb05b7a28266895, 0x0c84ee012b39bf21};
  fiat_n384_mul (out, arg, r2n);
}

// input: u8[48], BIG endian
// output: fe, NOT montgomery form
static void
fe_from_bytes (fe out, const uint8_t s[BYTES])
{
  for (size_t i = 0; i < LIMBS; i++) {
    uint64_t limb = 0;
    for (size_t j = 0; j < 8; j++) {
      uint8_t b = s[i * 8 + j];
      limb <<= 8;
      limb |= b;
    }
    out[LIMBS-1-i] = limb;
  }
}

// input: fe, NOT montgomery form, little-endian
// output: u8[48], BIG endian.
static void
fe_to_bytes (uint8_t out[BYTES], const fe arg1)
{
  for (size_t i = 0; i < LIMBS; i++) {
    uint64_t limb = arg1[LIMBS-1-i];
    for (size_t j = 0; j < 8; j++) {
      out[i * 8 + j] = 0xff & (limb >> ((7-j)*8));
    }
  }
}

// 2015 Renes-Costello-Batina "Complete addition formulas for prime order elliptic curves"
// https://www.hyperelliptic.org/EFD/g1p/auto-shortw-projective.html#doubling-dbl-2015-rcb
static void
dbl_2015_rcb (ecph ro, const ecph ri) // ro = ri + ri
{
  fe t0,t1,t2,t3;
#define X1 ri[0]
#define Y1 ri[1]
#define Z1 ri[2]
#define X3 ro[0]
#define Y3 ro[1]
#define Z3 ro[2]
  FE_MUL (t0, X1, X1);
  FE_MUL (t1, Y1, Y1);
  FE_MUL (t2, Z1, Z1);
  FE_MUL (t3, X1, Y1);
  FE_ADD (t3, t3, t3);
  FE_MUL (Z3, X1, Z1);
  FE_ADD (Z3, Z3, Z3);
  FE_MUL (X3, c_a, Z3);
  FE_MUL (Y3, c_b3, t2);
  FE_ADD (Y3, X3, Y3);
  FE_SUB (X3, t1, Y3);
  FE_ADD (Y3, t1, Y3);
  FE_MUL (Y3, X3, Y3);
  FE_MUL (X3, t3, X3);
  FE_MUL (Z3, c_b3, Z3);
  FE_MUL (t2, c_a, t2);
  FE_SUB (t3, t0, t2);
  FE_MUL (t3, c_a, t3);
  FE_ADD (t3, t3, Z3);
  FE_ADD (Z3, t0, t0);
  FE_ADD (t0, Z3, t0);
  FE_ADD (t0, t0, t2);
  FE_MUL (t0, t0, t3);
  FE_ADD (Y3, Y3, t0);
  FE_MUL (t2, Y1, Z1);
  FE_ADD (t2, t2, t2);
  FE_MUL (t0, t2, t3);
  FE_SUB (X3, X3, t0);
  FE_MUL (Z3, t2, t1);
  FE_ADD (Z3, Z3, Z3);
  FE_ADD (Z3, Z3, Z3);
#undef X1
#undef Y1
#undef Z1
#undef X3
#undef Y3
#undef Z3
}

// https://www.hyperelliptic.org/EFD/g1p/auto-shortw-projective.html#addition-add-2015-rcb
static void
add_2015_rcb (ecph ro, const ecph ra, const ecph rb) // ro = ra + rb
{
  fe t0,t1,t2,t3,t4,t5;
#define X1 ra[0]
#define Y1 ra[1]
#define Z1 ra[2]
#define X2 rb[0]
#define Y2 rb[1]
#define Z2 rb[2]
#define X3 ro[0]
#define Y3 ro[1]
#define Z3 ro[2]
  FE_MUL (t0, X1, X2);
  FE_MUL (t1, Y1, Y2);
  FE_MUL (t2, Z1, Z2);
  FE_ADD (t3, X1, Y1);
  FE_ADD (t4, X2, Y2);
  FE_MUL (t3, t3, t4);
  FE_ADD (t4, t0, t1);
  FE_SUB (t3, t3, t4);
  FE_ADD (t4, X1, Z1);
  FE_ADD (t5, X2, Z2);
  FE_MUL (t4, t4, t5);
  FE_ADD (t5, t0, t2);
  FE_SUB (t4, t4, t5);
  FE_ADD (t5, Y1, Z1);
  FE_ADD (X3, Y2, Z2);
  FE_MUL (t5, t5, X3);
  FE_ADD (X3, t1, t2);
  FE_SUB (t5, t5, X3);
  FE_MUL (Z3, c_a, t4);
  FE_MUL (X3, c_b3, t2);
  FE_ADD (Z3, X3, Z3);
  FE_SUB (X3, t1, Z3);
  FE_ADD (Z3, t1, Z3);
  FE_MUL (Y3, X3, Z3);
  FE_ADD (t1, t0, t0);
  FE_ADD (t1, t1, t0);
  FE_MUL (t2, c_a, t2);
  FE_MUL (t4, c_b3, t4);
  FE_ADD (t1, t1, t2);
  FE_SUB (t2, t0, t2);
  FE_MUL (t2, c_a, t2);
  FE_ADD (t4, t4, t2);
  FE_MUL (t0, t1, t4);
  FE_ADD (Y3, Y3, t0);
  FE_MUL (t0, t5, t4);
  FE_MUL (X3, t3, X3);
  FE_SUB (X3, X3, t0);
  FE_MUL (t0, t3, t1);
  FE_MUL (Z3, t5, Z3);
  FE_ADD (Z3, Z3, t0);
#undef X1
#undef Y1
#undef Z1
#undef X2
#undef Y2
#undef Z2
#undef X3
#undef Y3
#undef Z3
}

// the sign bit of a saturated (LIMBS+1 limb) two's-complement value.
static void
fe_sat_sign_bit (uint8_t * out1, const uint64_t arg1[LIMBS+1]) {
  *out1 = (uint8_t)((arg1[LIMBS]) >> 63);
}

// constant-time conditional swap: if bit, swap a and b.
// the work done and the memory touched are the same whether or not
//   the swap happens, so the (secret) bit doesn't leak through timing,
//   branch prediction or the cache.
static void
ecph_cswap (ecph a, ecph b, uint64_t bit)
{
  uint64_t mask = (uint64_t) 0 - (bit & 1);
#if defined(__GNUC__) || defined(__clang__)
  // keep the compiler from turning the mask back into a branch.
  __asm__ ("" : "+r" (mask));
#endif
  for (size_t i = 0; i < 3; i++) {
    for (size_t j = 0; j < LIMBS; j++) {
      uint64_t t = mask & (a[i][j] ^ b[i][j]);
      a[i][j] ^= t;
      b[i][j] ^= t;
    }
  }
}

// compute kP using the montgomery ladder, most significant bit first.
// input: k[48] is in big-endian form, NOT montgomery form.
//        P is a homogenous elliptic curve point, coordinates in montgomery form.
// output: kP, homogeneous, coordinates in montgomery form.
//
// k is secret (the ECDSA nonce, or a private key), so this runs in
//   constant time: every one of the 384 bits gets the same
//   cswap/add/double/cswap sequence, with no branches on k.  The
//   complete formulas need no special case for infinity or doubling.
static void
p384_scalarmult (ecph out, const uint8_t k[BYTES], const ecph P)
{
  ecph r0, r1, sum, dbl;
  ecph_copy (r0, p_inf);      // r0 = (0 : 1 : 0)
  ecph_copy (r1, P);          // r1 = (x : y : 1)
  for (size_t i = 0; i < BYTES; i++) {
    uint8_t di = k[i];
    for (size_t j = 0; j < 8; j++) {
      uint64_t bit = (di >> (7 - j)) & 1;
      // invariant: r1 = r0 + P.
      // bit=0: (r0, r1) = (2*r0, r0+r1)
      // bit=1: (r0, r1) = (r0+r1, 2*r1)
      ecph_cswap (r0, r1, bit);
      // the formulas don't allow their output to alias an input.
      add_2015_rcb (sum, r0, r1);
      dbl_2015_rcb (dbl, r0);
      ecph_copy (r0, dbl);
      ecph_copy (r1, sum);
      ecph_cswap (r0, r1, bit);
    }
  }
  ecph_copy (out, r0);
}

// Bernstein-Yang Inversion.  divstep is generated by fiat-crypto.
// "High-assurance field inversion for curve-based cryptography"
// https://eprint.iacr.org/2021/549.pdf
// following fiat-crypto's `inversion/c/inversion_template.c`.
//
// for a d-bit modulus (d >= 46), floor((49d + 57) / 17) divsteps
//  always reach g = 0: 1110 for d = 384 (an even number, so the result
//  ends up back in f and v).
//
// input g is in the montgomery domain (g = xR), and so is the output
//  (x^-1 R).  v and r follow ordinary arithmetic mod m through the
//  divsteps, starting from 0 and 1, and end at +-g^-1 2^N (N = 1110),
//  so precomp = R^3 2^-N mod m makes mul(v, precomp) = +-x^-1 R.  for
//  both p and n that is 2^(3*384 - 1110) = 2^42.  (fiat-crypto's own
//  divstep_precomp, R 2^-N, goes with its template, which starts r at
//  the montgomery one and takes g out of the montgomery domain.)
#define DIVSTEPS 1110
#define PRECOMP {0x40000000000, 0, 0, 0, 0, 0}

static void
inverse (uint64_t out[LIMBS], const uint64_t g0[LIMBS+1])
{
  uint64_t h[LIMBS], precomp[LIMBS] = PRECOMP;
  // the prime p, little-endian, with a sign limb.
  uint64_t f1[LIMBS+1], g1[LIMBS+1], f[LIMBS+1] = {0x00000000ffffffff, 0xffffffff00000000, 0xfffffffffffffffe, 0xffffffffffffffff, 0xffffffffffffffff, 0xffffffffffffffff, 0x0};
  uint64_t g[LIMBS+1];
  uint64_t v1[LIMBS], v[LIMBS] = {0, 0, 0, 0, 0, 0};
  uint64_t r1[LIMBS], r[LIMBS] = {1, 0, 0, 0, 0, 0};
  uint64_t d, d1;
  uint8_t s;
  for (size_t i = 0; i < LIMBS+1; i++) {
    g[i] = g0[i];
  }
  d = 1;
  for (int i = 0; i < DIVSTEPS; i += 2) {
    fiat_p384_divstep (&d1, f1, g1, v1, r1, d, f, g, v, r);
    fiat_p384_divstep (&d, f, g, v, r, d1, f1, g1, v1, r1);
  }
  fe_sat_sign_bit (&s, f);
  fiat_p384_mul (out, v, precomp);
  fiat_p384_opp (h, out);
  fiat_p384_selectznz (out, s, out, h);
}

// same, but mod the group order n.
static void
inverse_n (uint64_t out[LIMBS], const uint64_t g0[LIMBS+1])
{
  uint64_t h[LIMBS], precomp[LIMBS] = PRECOMP;
  // the group order n, little-endian, with a sign limb.
  uint64_t f1[LIMBS+1], g1[LIMBS+1], f[LIMBS+1] = {0xecec196accc52973, 0x581a0db248b0a77a, 0xc7634d81f4372ddf, 0xffffffffffffffff, 0xffffffffffffffff, 0xffffffffffffffff, 0x0};
  uint64_t g[LIMBS+1];
  uint64_t v1[LIMBS], v[LIMBS] = {0, 0, 0, 0, 0, 0};
  uint64_t r1[LIMBS], r[LIMBS] = {1, 0, 0, 0, 0, 0};
  uint64_t d, d1;
  uint8_t s;
  for (size_t i = 0; i < LIMBS+1; i++) {
    g[i] = g0[i];
  }
  d = 1;
  for (int i = 0; i < DIVSTEPS; i += 2) {
    fiat_n384_divstep (&d1, f1, g1, v1, r1, d, f, g, v, r);
    fiat_n384_divstep (&d, f, g, v, r, d1, f1, g1, v1, r1);
  }
  fe_sat_sign_bit (&s, f);
  fiat_n384_mul (out, v, precomp);
  fiat_n384_opp (h, out);
  // (selectznz is the same function for either modulus.)
  fiat_p384_selectznz (out, s, out, h);
}

// input: P = homogeneous point in montgomery form.
// output: (out_x, out_y) = standard elliptic curve point, coords in montgomery form.
static void
from_homogenous (fe out_x, fe out_y, const ecph P)
{
  // x = X/Z = X * Z^-1 and y = Y/Z = Y * Z^-1
  // (inverse wants an extra, sign limb.)
  uint64_t Zsat[LIMBS+1] = {P[2][0], P[2][1], P[2][2], P[2][3], P[2][4], P[2][5], 0};
  fe Zinv;
  inverse (Zinv, Zsat);
  fiat_p384_mul (out_x, P[0], Zinv);
  fiat_p384_mul (out_y, P[1], Zinv);
}

// x mod n, for 0 <= x < 2n: x, or x - n.  NOT montgomery form.
// (a coordinate below p, and any 384-bit hash, are below 2n.)
// constant time: the subtraction is always done, and the result selected.
static void
reduce_n (fe out, const fe x)
{
  fe d;
  uint8_t borrow = 0;
  for (size_t i = 0; i < LIMBS; i++) {
    fiat_p384_subborrowx_u64 (&d[i], &borrow, borrow, x[i], c_n_raw[i]);
  }
  // borrow = (x < n): keep x.
  fiat_p384_selectznz (out, borrow, d, x);
}

// big-endian bytes (below 2n) to the n montgomery domain.
static void
be_bytes_to_mont_n (fe out, const uint8_t in[BYTES])
{
  fe x, xr;
  fe_from_bytes (x, in);
  reduce_n (xr, x);
  n384_tm (out, xr);
}

// inputs: all are in BIG endian form.
//     sk (secret key)
//     k (nonce/rfc6979)
//     h (hashed msg)
// outputs: in BIG endian form.
//     out_r, out_s
//
// r = (kG).x mod n, s = k^-1 (h + r sk) mod n.  every value that enters
//  the n montgomery domain is reduced mod n first: montgomery
//  multiplication requires inputs below the modulus.
void
p384_ecdsa_sign (uint8_t out_r[BYTES], uint8_t out_s[BYTES],
                 const uint8_t sk[BYTES], const uint8_t k[BYTES], const uint8_t h[BYTES])
{
  ecph kG;
  fe kG_x, kG_y, x, xr;
  fe km, kinv, sk_m, zm, rm, t0, t1, sm, r0, s0;
  p384_scalarmult (kG, k, p_g);
  from_homogenous (kG_x, kG_y, kG);
  p384_fm (x, kG_x);           // x < p < 2n
  reduce_n (xr, x);            // r = x mod n
  n384_tm (rm, xr);
  be_bytes_to_mont_n (km, k);
  uint64_t ksat[LIMBS+1] = {km[0], km[1], km[2], km[3], km[4], km[5], 0};
  inverse_n (kinv, ksat);
  be_bytes_to_mont_n (sk_m, sk);
  be_bytes_to_mont_n (zm, h);
  fiat_n384_mul (t0, rm, sk_m);
  fiat_n384_add (t1, zm, t0);
  fiat_n384_mul (sm, t1, kinv);
  n384_fm (r0, rm);
  n384_fm (s0, sm);
  fe_to_bytes (out_r, r0);
  fe_to_bytes (out_s, s0);
}

// compute the public key for secret key sk.
// input: sk in BIG endian form.
// outputs: the affine point (x, y), each in BIG endian form.
void
p384_public_key (uint8_t out_x[BYTES], uint8_t out_y[BYTES], const uint8_t sk[BYTES])
{
  ecph P;
  fe x_m, y_m, x, y;
  p384_scalarmult (P, sk, p_g);
  from_homogenous (x_m, y_m, P);
  p384_fm (x, x_m);
  p384_fm (y, y_m);
  fe_to_bytes (out_x, x);
  fe_to_bytes (out_y, y);
}

// --------------------------------------------------------------------------------
// ECDH (as TLS 1.3 uses it for secp384r1, rfc8446 7.4.2)
// --------------------------------------------------------------------------------

// the field prime p, big-endian.
static const uint8_t p384_p_bytes[BYTES] = {
  0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
  0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xfe,
  0xff, 0xff, 0xff, 0xff, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xff, 0xff, 0xff, 0xff,
};

// is the big-endian s < p?  (s is public: this may branch.)
static int
bytes_lt_p (const uint8_t s[BYTES])
{
  for (size_t i = 0; i < BYTES; i++) {
    if (s[i] != p384_p_bytes[i]) {
      return s[i] < p384_p_bytes[i];
    }
  }
  return 0;
}

static int
fe_equal (const fe a, const fe b)
{
  uint64_t diff = 0;
  for (size_t i = 0; i < LIMBS; i++) {
    diff |= a[i] ^ b[i];
  }
  return diff == 0;
}

// the shared secret for our secret key sk and the peer's public key
//  (px, py): the x coordinate of sk * (px, py).
// inputs: sk in [1, n-1], px, py, all BIG endian.
// output: out_x, BIG endian.
// returns 0, or -1 if (px, py) is not a point on the curve (every point
//  is checked: see include/p256/README.md).
int
p384_ecdh (uint8_t out_x[BYTES], const uint8_t sk[BYTES], const uint8_t px[BYTES], const uint8_t py[BYTES])
{
  fe x, y, t0, t1, lhs, rhs, x_m, y_m, zero = {0, 0, 0, 0, 0, 0};
  ecph P, R;
  if (!bytes_lt_p (px) || !bytes_lt_p (py)) {
    return -1;
  }
  fe_from_bytes (t0, px);
  fe_from_bytes (t1, py);
  p384_tm (x, t0);
  p384_tm (y, t1);
  // y^2 = x^3 + ax + b, times 3 (we have 3b, c_b3):
  //  3y^2 = 3(x^3 + ax) + 3b
  FE_MUL (t0, y, y);
  FE_ADD (lhs, t0, t0);
  FE_ADD (lhs, lhs, t0);
  FE_MUL (t0, x, x);
  FE_MUL (t0, t0, x);
  FE_MUL (t1, c_a, x);
  FE_ADD (t0, t0, t1);
  FE_ADD (rhs, t0, t0);
  FE_ADD (rhs, rhs, t0);
  FE_ADD (rhs, rhs, c_b3);
  if (!fe_equal (lhs, rhs)) {
    return -1;
  }
  fe_copy (P[0], x);
  fe_copy (P[1], y);
  fe_copy (P[2], p_g[2]); // 1, in the montgomery domain
  p384_scalarmult (R, sk, P);
  // P is on a curve of prime order and sk < n, so R can't be the
  //  point at infinity; but a bad sk could make it so.
  if (fe_equal (R[2], zero)) {
    return -1;
  }
  from_homogenous (x_m, y_m, R);
  p384_fm (t0, x_m);
  fe_to_bytes (out_x, t0);
  return 0;
}
