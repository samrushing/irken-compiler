;; -*- Mode: Irken -*-

;; P-384 (secp384r1) ECDSA signing and ECDH, using include/p384.
;;  (the same as lib/crypto/p256.scm, with SHA-384.)
;;
;; secret keys, nonces and the r, s, x, y values are all 48-byte
;;  big-endian strings.

(require "lib/asn1/ber.scm")
(require "lib/crypto/sodium.scm")
(require-ffi 'p384_ecdsa)

;; the interface, ffi/p384_ecdsa_ffi.scm, isn't in the repository: the
;;  bootstrap generates it (util/gen_ffis.py).

;; the group order n, big-endian.
(define p384-n
  (string-append
   "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"
   "\xff\xff\xff\xff\xff\xff\xff\xff\xc7\x63\x4d\x81\xf4\x37\x2d\xdf"
   "\x58\x1a\x0d\xb2\x48\xb0\xa7\x7a\xec\xec\x19\x6a\xcc\xc5\x29\x73"))

(define (p384-string->u8* s)
  (%c-cast uchar (%string->cref #f s)))

;; is the 48-byte big-endian string s a valid scalar, i.e. 1 <= s < n?
;; the candidate becomes a nonce or a secret key, so this looks at
;;  every byte and doesn't branch on their values (see p256-scalar-ok?).
(define (p384-scalar-ok? s)
  (let ((lt 0)     ;; 1 once we know s < n
        (gt 0)     ;; 1 once we know s > n
        (acc 0))   ;; OR of all the bytes
    (for-range i 48
      (let ((a (char->int (string-ref s i)))
            (b (char->int (string-ref p384-n i)))
            (undecided (logxor 1 (logior lt gt))))
        ;; (x >> 8) & 1 is 1 iff x < 0, for -255 <= x <= 255.
        (set! lt (logior lt (logand undecided (logand 1 (>> (- a b) 8)))))
        (set! gt (logior gt (logand undecided (logand 1 (>> (- b a) 8)))))
        (set! acc (logior acc a))))
    (and (= lt 1) (> acc 0))))

;; a uniformly random scalar in [1, n-1].
(define (p384-random-scalar RNG)
  (let loop ((k (RNG 48)))
    (if (p384-scalar-ok? k)
        k
        (loop (RNG 48)))))

;; generate a new secret key.
(define (p384-make-key RNG)
  (p384-random-scalar RNG))

;; the public key for <sk>, as a 97-byte uncompressed point: 04 || x || y.
(define (p384-public-key sk)
  (let ((x (make-string 48))
        (y (make-string 48)))
    (p384_ecdsa/p384_public_key
     (p384-string->u8* x)
     (p384-string->u8* y)
     (p384-string->u8* sk))
    (string-append "\x04" x y)))

;; sign message <m> (hashed with sha384) with secret key <sk>,
;;  returning r || s, 48 bytes each (as JWS ES384 wants).
(define (p384-sign-raw m sk RNG)
  (let ((h (sha384 m))
        (k (p384-random-scalar RNG))
        (r (make-string 48))
        (s (make-string 48)))
    (p384_ecdsa/p384_ecdsa_sign
     (p384-string->u8* r)
     (p384-string->u8* s)
     (p384-string->u8* sk)
     (p384-string->u8* k)
     (p384-string->u8* h))
    (string-append r s)))

;; sign message <m> with secret key <sk>, returning the DER-encoded
;;  ECDSA-Sig-Value: SEQUENCE { INTEGER r, INTEGER s }
(define (p384-sign m sk RNG)
  (let ((rs (p384-sign-raw m sk RNG)))
    (asn1->ber
     (ber:SEQUENCE
      (list (ber/uint (substring rs 0 48))
            (ber/uint (substring rs 48 96)))))))

;; ECDH: the shared secret (the x coordinate, 48 bytes) for our secret
;;  key <sk> and the peer's public key <peer>, a 97-byte uncompressed
;;  point: 04 || x || y.  (maybe:no) if <peer> isn't a point on the curve.
(define (p384-ecdh sk peer)
  (if (or (not (= (string-length peer) 97))
          (not (= 4 (char->int (string-ref peer 0)))))
      (maybe:no)
      (let ((px (substring peer 1 49))
            (py (substring peer 49 97))
            (x (make-string 48)))
        (if (= 0 (p384_ecdsa/p384_ecdh
                  (p384-string->u8* x)
                  (p384-string->u8* sk)
                  (p384-string->u8* px)
                  (p384-string->u8* py)))
            (maybe:yes x)
            (maybe:no)))))
