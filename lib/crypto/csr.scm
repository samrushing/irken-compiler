;; -*- Mode: Irken -*-

;; EC keys (P-256 and P-384) and certificate signing requests
;;  (rfc2986), for getting certificates from a CA.

(require "lib/asn1/ber.scm")
(require "lib/crypto/pem.scm")
(require "lib/crypto/p256.scm")
(require "lib/crypto/p384.scm")

(define oid-ecPublicKey        '(1 2 840 10045 2 1))
(define oid-prime256v1         '(1 2 840 10045 3 1 7))
(define oid-secp384r1          '(1 3 132 0 34))
(define oid-ecdsa-with-SHA256  '(1 2 840 10045 4 3 2))
(define oid-ecdsa-with-SHA384  '(1 2 840 10045 4 3 3))
(define oid-extensionRequest   '(1 2 840 113549 1 9 14))

;; what differs between the curves.  (sign hashes with the curve's
;;  hash: SHA-256 for P-256, SHA-384 for P-384.)
(define ec-p256
  {name="P-256" oid=oid-prime256v1 sig-oid=oid-ecdsa-with-SHA256
   make-key=p256-make-key public-key=p256-public-key sign=p256-sign})

(define ec-p384
  {name="P-384" oid=oid-secp384r1 sig-oid=oid-ecdsa-with-SHA384
   make-key=p384-make-key public-key=p384-public-key sign=p384-sign})

;; SubjectPublicKeyInfo for a public key (04 || x || y)
(define (ec-spki curve pub)
  (ber:SEQUENCE
   (list (ber:SEQUENCE (list (ber:OID oid-ecPublicKey) (ber:OID curve.oid)))
         (BITSTRING0 pub))))

;; rfc5958 OneAsymmetricKey (PKCS#8) wrapping an rfc5915 ECPrivateKey:
;;  what openssl writes, and what read-skey reads.
(define (ec-pkcs8 curve sk)
  (ber:SEQUENCE
   (list (ber:INTEGER 0)
         (ber:SEQUENCE (list (ber:OID oid-ecPublicKey) (ber:OID curve.oid)))
         (OCTETSTRING
          (asn1->ber
           (ber:SEQUENCE
            (list (ber:INTEGER 1)
                  (OCTETSTRING sk)
                  (ber:CONTEXT 1 (list (BITSTRING0 (curve.public-key sk)))))))))))

(define (p256-spki pub) (ec-spki ec-p256 pub))
(define (p256-pkcs8 sk) (ec-pkcs8 ec-p256 sk))

(define (write-pem path kind der mode)
  (let ((file (file/open-write path #t mode)))
    (for s (pem-write-gen (string-generator der) kind)
      (file/write file s))
    (file/flush file)
    (file/close file)))

(define (pem-string kind der)
  (string-concat (generator->list (pem-write-gen (string-generator der) kind))))

;; a DER CertificationRequest for <names> (DNS names), signed by <sk>,
;;  a key on <curve>.  the subject is CN=<first name>; all the names go
;;  in subjectAltName.
(define (ec-csr curve names sk RNG)
  (let ((attr (ber:SEQUENCE (list (ber:OID '(2 5 4 3))
                                  (ber:STRING (asn1string:UTF8) (first names)))))
        (subject (ber:SEQUENCE (list (ber:SET (list attr)))))
        (alt-names (ber:SEQUENCE
                    (map (lambda (name) (ber:RAW (asn1class:ctxt) #f 2 name)) names)))
        (san-ext (ber:SEQUENCE (list (ber:OID '(2 5 29 17))
                                     (OCTETSTRING (asn1->ber alt-names)))))
        ;; Attribute { extensionRequest, SET { Extensions } }
        (ext-req (ber:SEQUENCE (list (ber:OID oid-extensionRequest)
                                     (ber:SET (list (ber:SEQUENCE (list san-ext)))))))
        (info (ber:SEQUENCE (list (ber:INTEGER 0)
                                  subject
                                  (ec-spki curve (curve.public-key sk))
                                  ;; attributes [0] IMPLICIT SET OF Attribute
                                  (ber:CONTEXT 0 (list ext-req)))))
        (sig (curve.sign (asn1->ber info) sk RNG)))
    (asn1->ber
     (ber:SEQUENCE (list info
                         (ber:SEQUENCE (list (ber:OID curve.sig-oid)))
                         (BITSTRING0 sig))))))

(define (p256-csr names sk RNG) (ec-csr ec-p256 names sk RNG))
