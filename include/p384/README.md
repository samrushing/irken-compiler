# P-384 ECDSA signing and ECDH

The same thing as `include/p256`, for NIST P-384 (secp384r1): ECDSA
signing, the public key for a private key, and ECDH.  The design,
interface conventions and reasons are all in `include/p256/README.md`;
this file covers what differs.

## Why P-384 too

On 2026-12-03 Chrome announced that from 2027-03-15 it will stop trusting
certificate authority keys on P-256, and encouraged sites to move their
own keys off P-256 as well.  P-384 is the obvious successor: the CA
hierarchies are already there, and it's in TLS 1.3 alongside P-256.

## Differences from P-256

* **Six 64-bit limbs**, 48-byte big-endian strings everywhere:

  ```c
  void p384_ecdsa_sign (uint8_t out_r[48], uint8_t out_s[48],
                        const uint8_t sk[48], const uint8_t k[48], const uint8_t h[48]);
  void p384_public_key (uint8_t out_x[48], uint8_t out_y[48], const uint8_t sk[48]);
  int  p384_ecdh (uint8_t out_x[48], const uint8_t sk[48],
                  const uint8_t px[48], const uint8_t py[48]);
  ```

  `h` is the SHA-384 of the message (lib/crypto/sodium.scm's `sha384`).

* **Generated files.**  `p384_64.c` (mod p) and `n384_64.c` (mod n) come
  from fiat-crypto's unified `fiat_crypto` binary, asking only for the
  operations `p384_ec.c` uses:

      fiat_crypto word-by-word-montgomery --static p384 64 '2^384 - 2^128 - 2^96 + 2^32 - 1' add sub opp mul divstep selectznz
      fiat_crypto word-by-word-montgomery --static n384 64 <n in decimal> add opp mul divstep

  (the exact invocations are at the top of each file).  The functions
  are identical, but for their names, to fiat-crypto's own
  `fiat-c/src/p384_64.c` and `p384_scalar_64.c`, which carry every
  operation and are about 2.7 times the size.

* **Inversion: 1110 divsteps, precomp = 2^42.**  For a d-bit modulus,
  floor((49d + 57)/17) divsteps always finish: 741 for P-256, 1110 for
  P-384.  Through the divsteps v and r follow ordinary arithmetic mod m,
  starting from 0 and 1; the input is in the Montgomery domain (xR) and so
  is the output (x^-1 R).  That makes the final multiplier
  R^3 2^-N mod m, which for P-256 is 2^27 (the value in `p256_ec.c`) and
  for P-384 2^(1152 - 1110) = 2^42, for both p and n.  fiat-crypto's own
  `divstep_precomp` is R 2^-N: its inversion template starts r at the
  Montgomery one and takes its input out of the Montgomery domain.
  1110 is even, so (unlike P-256's 741) there's no final odd divstep.

* **Values are reduced mod n before they enter the n domain.**  Montgomery
  multiplication requires inputs below the modulus.  The x coordinate of
  kG is below p, and a hash below 2^384, and both are below 2n here, so a
  constant-time conditional subtraction (`reduce_n`) reduces them; s
  comes out of fiat-crypto's arithmetic already reduced.  (`p256_ec.c`
  instead reduces r and s with `sub_mod_n`, which compares them as if
  they were in the p domain: wrong for about 1 value in 2^130, so it has
  never mattered in practice.)

## Using it from Irken

`ffi/p384_ecdsa.ffi`, which the bootstrap generates (`util/gen_ffis.py`),
and `lib/crypto/p384.scm`: the same functions as `lib/crypto/p256.scm`,
with `p384-` names, SHA-384, and 48-byte values.

## Testing

`tests/p384/` checks signatures, public keys and ECDH against python's
`ecdsa` package: the RFC 6979 A.2.6 vector, edge-case scalars and nonces,
hashes at and above n, random cases, and points that must be refused:

    cc -O2 -I include/p384 -o /tmp/p384kat tests/p384/kat.c include/p384/p384_ec.c
    python3 tests/p384/check.py /tmp/p384kat 500

`test/crypto/t_p384.scm` checks the Irken side, and
`test/data/t_ec_curves.scm` the bignum reference in `demo/ec`.

## License

The fiat-crypto generated files carry fiat-crypto's license (MIT /
Apache-2.0 / BSD-1-Clause, at your option).
