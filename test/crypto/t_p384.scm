;; -*- Mode: Irken -*-

;; P-384 (include/p384, lib/crypto/p384.scm): the RFC 6979 A.2.6 key and
;;  signature (SHA-384, "sample"), ECDH both ways with a second key, and
;;  points that must be refused.  (expected values: rfc6979, and python's
;;  ecdsa package.)

;; skip: b -- the VM can't link include/p384's C.

(include "lib/basis.scm")
(require "lib/codecs/hex.scm")
(require "lib/crypto/sodium.scm")
(require "lib/asn1/ber.scm")
(require "lib/crypto/p384.scm")

(define sk1 (hex->string "6b9d3dad2e1b8c1c05b19875b6659f4de23c3b667bf297ba9aa47740787137d896d5724e4c70a825f872c9ea60d2edf5"))
(define sk2 (hex->string "d116fabb55bd7914105a014b899171582467f846d6bc65fb66b52b8b77f63cd90457f88fe2708e7b7b8bbea95a07eb11"))
;; the RFC's nonce for SHA-384 and "sample", fed in as the "random" one.
(define k (hex->string "94ed910d1a099dad3254e9242ae85abde4ba15168eaf0ca87a555fd56d10fbca2907e3e83ba95368623b8c4686915cf9"))

(define (show m)
  (match m with
    (maybe:yes x) -> (printf (string->hex x) "\n")
    (maybe:no)    -> (printf "refused\n")))

(let ((pub1 (p384-public-key sk1))
      (pub2 (p384-public-key sk2))
      (rs (p384-sign-raw "sample" sk1 (lambda (n) k))))
  (printf (string->hex (substring pub1 1 49)) "\n")
  (printf (string->hex (substring pub1 49 97)) "\n")
  (printf (string->hex (substring rs 0 48)) "\n")
  (printf (string->hex (substring rs 48 96)) "\n")
  (show (p384-ecdh sk1 pub2))
  (show (p384-ecdh sk2 pub1))
  ;; off the curve
  (show (p384-ecdh sk1 (string-append (substring pub2 0 96) (int->string 7))))
  ;; x = p
  (show (p384-ecdh sk1 (string-append "\x04" (hex->string "fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffeffffffff0000000000000000ffffffff") (substring pub2 49 97))))
  ;; not uncompressed, wrong length
  (show (p384-ecdh sk1 (string-append "\x02" (substring pub2 1 49))))
  (show (p384-ecdh sk1 "")))

;; => ec3a4e415b4e19a4568618029f427fa5da9a8bc4ae92e02e06aae5286b300c64def8f0ea9055866064a254515480bc13
;; => 8015d9b72d7d57244ea8ef9ac0c621896708a59367f9dfb9f54ca84b3f1c9db1288b231c3ae0d4fe7344fd2533264720
;; => 94edbb92a5ecb8aad4736e56c691916b3f88140666ce9fa73d64c4ea95ad133c81a648152e44acf96e36dd1e80fabe46
;; => 99ef4aeb15f178cea1fe40db2603138f130e740a19624526203b6351d0a3a94fa329c145786e679e7b82c71a38628ac8
;; => 5bd07745a32b2ecd37ba864d78101d0e10552a35362e9d9e0b9c70715ce87d2f36e09e3ecdb49ab643d3fe17cd37327d
;; => 5bd07745a32b2ecd37ba864d78101d0e10552a35362e9d9e0b9c70715ce87d2f36e09e3ecdb49ab643d3fe17cd37327d
;; => refused
;; => refused
;; => refused
;; => refused
