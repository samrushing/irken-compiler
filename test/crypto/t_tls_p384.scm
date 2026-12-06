;; -*- Mode: Irken -*-

;; P-384 in doom/tls and lib/crypto/csr.scm: read a P-384 PKCS#8 key,
;;  sign with its TLS signer and check the signature with the bignum
;;  verifier (lib/crypto/ecdsa.scm), a P-384 key exchange both ways, and
;;  a P-384 CSR whose signature checks.  (test/crypto/t_tls_p384.pem is a
;;  throwaway key made for this test, with `openssl genpkey`.)

;; skip: b -- the VM can't link include/p384's C.

(require "lib/basis.scm")
(require "lib/codecs/hex.scm")
(require "lib/urandom.scm")
(require "lib/crypto/ecdsa.scm")
(require "lib/crypto/csr.scm")
(require "doom/tls/kex.scm")
(require "doom/tls/signer.scm")

(define RNG (urandom-make))

(define same-oid?
  () ()             -> #t
  (a . as) (b . bs) -> (and (= a b) (same-oid? as bs))
  _ _               -> #f)

(define expected-pub
  (hex->string "04d1e4f2070e24b817e2d78a17538f7f1de49c2830372060ca54a1fb78deda030563a5d8b6743427efad3630fe3ba071779a83a935a2c89d41e23f9113798d50c7e914bd3846c402a3b7ea7a1e9c7ae0c00ae47405034b37a7b21083ed3b6dbe17"))

(define sk
  (match (read-skey "test/crypto/t_tls_p384.pem") with
    (skey:p384 k) -> k
    _ -> (raise (:NotP384))))

(define pub (p384-public-key sk))
(printf (bool (string=? pub expected-pub)) "\n")

;; the TLS signer: ecdsa_secp384r1_sha384, a DER signature over SHA-384.
(let ((signer (make-signer (skey:p384 sk)))
      (tbs "the TLS 1.3 CertificateVerify content")
      (sig (signer.sign tbs RNG)))
  (printf (int (sigalg->int signer.sigalg)) "\n")
  (printf (bool (ecdsa-verify ec-curve-p384 (sha384 tbs) sig pub)) "\n")
  (printf (bool (ecdsa-verify ec-curve-p384 (sha384 "something else") sig pub)) "\n"))

;; key exchange, both ways.
(let ((a (make-kex (named-group:secp384r1)))
      (b (make-kex (named-group:secp384r1))))
  (a.gen)
  (b.gen)
  (printf (int a.size) " " (int (string-length (a.get-pub))) "\n")
  (let ((s1 (a.gen-shared (b.get-pub)))
        (s2 (b.gen-shared (a.get-pub))))
    (printf (int (string-length s1)) " " (bool (string=? s1 s2)) "\n")))

;; PKCS#8 we write, read back.
(match (decode-skey (ber->asn1 (asn1->ber (ec-pkcs8 ec-p384 sk)))) with
  (skey:p384 k) -> (printf (bool (string=? k sk)) "\n")
  _ -> (printf "not p384\n"))

;; a CSR: the signature over the CertificationRequestInfo, by the key in
;;  its SubjectPublicKeyInfo, with ecdsa-with-SHA384.
(define bits
  (ber:STRING (asn1string:BIT) s) -> (substring s 1 (string-length s))
  _ -> "")

(define spki-key
  (ber:SEQUENCE (_ _ (ber:SEQUENCE (_ key)) _)) -> (bits key)
  _ -> "")

(match (ber->asn1 (ec-csr ec-p384 (list "a.example" "b.example") sk RNG)) with
  (ber:SEQUENCE (info (ber:SEQUENCE ((ber:OID sig-oid))) sig))
  -> (let ((key (spki-key info)))
       (printf (bool (same-oid? sig-oid oid-ecdsa-with-SHA384)) " "
               (bool (string=? key pub)) " "
               (bool (ecdsa-verify ec-curve-p384 (sha384 (asn1->ber info)) (bits sig) key)) "\n"))
  _ -> (printf "bad csr\n"))

;; => #t
;; => 1283
;; => #t
;; => #f
;; => 97 97
;; => 48 #t
;; => #t
;; => #t #t #t
