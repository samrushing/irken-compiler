;; -*- Mode: Irken -*-

;; demo/ec/ec.scm, the bignum reference for include/p256: ECDSA test
;;  vectors from RFC 6979 (A.2.5 P-256/SHA-256 and A.2.6 P-384/SHA-384,
;;  message "sample"), and kG on P-384, P-521 and secp256k1 by both
;;  double-and-add and the projective Montgomery ladder.

(require "lib/basis.scm")
(require "demo/ec/ec.scm")

(define (check-sign curve sk k h)
  (let (((r s) (ecdsa-sign curve (hex->big sk) (hex->big k) (hex->big h))))
    (printf curve.name "\n r = " (big->hex r) "\n s = " (big->hex s) "\n")))

(define (check-kG curve k ex ey)
  (let ((c0 (make-curve curve))
        (want (ecp:point (hex->big ex) (hex->big ey)))
        (kG0 (c0.scalarmult (hex->big k) c0.g))
        (kG1 (c0.toa (c0.montyp (hex->big k) c0.g))))
    (printf curve.name " " (bool (magic=? kG0 want)) " " (bool (magic=? kG1 want)) "\n")))

(set-verbose-gc #f)

(check-sign secp256r1
            "c9afa9d845ba75166b5c215767b1d6934e50c3db36e89b127b8a622b120f6721"
            "a6e3c57dd01abe90086538398355dd4c3b17aa873382b0f24d6129493d8aad60"
            "af2bdbe1aa9b6ec1e2ade1d694f41fc71a831d0268e9891562113d8a62add1bf")
(check-sign secp384r1
            "6b9d3dad2e1b8c1c05b19875b6659f4de23c3b667bf297ba9aa47740787137d896d5724e4c70a825f872c9ea60d2edf5"
            "94ed910d1a099dad3254e9242ae85abde4ba15168eaf0ca87a555fd56d10fbca2907e3e83ba95368623b8c4686915cf9"
            "9a9083505bc92276aec4be312696ef7bf3bf603f4bbd381196a029f340585312313bca4a9b5b890efee42c77b1ee25fe")

(check-kG secp384r1
          "099f3c7034d4a2c699884d73a375a67f7624ef7c6b3c0f160647b67414dce655e35b538041e649ee3faef896783ab194"
          "667842d7d180ac2cde6f74f37551f55755c7645c20ef73e31634fe72b4c55ee6de3ac808acb4bdb4c88732aee95f41aa"
          "9482ed1fc0eeb9cafc4984625ccfc23f65032149e0e144ada024181535a0f38eeb9fcff3c2c947dae69b4c634573a81c")
(check-kG secp521r1
          "0037ade9319a89f4dabdb3ef411aaccca5123c61acab57b5393dce47608172a095aa85a30fe1c2952c6771d937ba9777f5957b2639bab072462f68c27a57382d4a52"
          "0015417e84dbf28c0ad3c278713349dc7df153c897a1891bd98bab4357c9ecbee1e3bf42e00b8e380aeae57c2d107564941885942af5a7f4601723c4195d176ced3e"
          "017cae20b6641d2eeb695786d8c946146239d099e18e1d5a514c739d7cb4a10ad8a788015ac405d7799dc75e7b7d5b6cf2261a6a7f1507438bf01beb6ca3926f9582")
(check-kG secp256k1
          "e9873d79c6d87dc0fb6a5778633389f4453213303da61f20bd67fc233aa33262"
          "588d202afcc1ee4ab5254c7847ec25b9a135bbda0f2bc69ee1a714749fd77dc9"
          "f88ff2a00d7e752d44cbe16e1ebcf0890b76ec7c78886109dee76ccfc8445424")

;; => secp256r1
;; =>  r = efd48b2aacb6a8fd1140dd9cd45e81d69d2c877b56aaf991c34d0ea84eaf3716
;; =>  s = f7cb1c942d657c41d436c7a1b6e29f65f3e900dbb9aff4064dc4ab2f843acda8
;; => secp384r1
;; =>  r = 94edbb92a5ecb8aad4736e56c691916b3f88140666ce9fa73d64c4ea95ad133c81a648152e44acf96e36dd1e80fabe46
;; =>  s = 99ef4aeb15f178cea1fe40db2603138f130e740a19624526203b6351d0a3a94fa329c145786e679e7b82c71a38628ac8
;; => secp384r1 #t #t
;; => secp521r1 #t #t
;; => secp256k1 #t #t
