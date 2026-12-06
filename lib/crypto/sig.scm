;; -*- Mode: Irken -*-

(require "lib/crypto/sodium.scm")
(require "lib/crypto/ctbig.scm")
(require "lib/crypto/pem.scm")
(require "lib/asn1/ber.scm")

;; PKCS #1 v2.2 (RFC 8017)

(define (read-pem-asn1 path)
  (with-file file (file/open-read path)
    (match ((pem-read-gen (file-char-generator file))) with
      (maybe:yes (:tuple kind ber))
      -> (:tuple kind (ber->asn1 ber))
      _
      -> (raise (:SIG/NoPEMFound path))
      )))

;; (define (read-skey path)
;;   (match (read-pem-asn1 path) with
;;     (:tuple "RSA PRIVATE KEY" asn1) -> (skey:rsa (decode-rsa-skey asn1))
;;     (:tuple "PRIVATE KEY" asn1)     -> (decode-skey asn1)
;;     (:tuple "EC PRIVATE KEY" asn1)  -> (decode-skey asn1)
;;     (:tuple kind _)                 -> (raise (:SIG/UnexpectedPEM kind))
;;     ))

(define (read-skey path)
  (with-file file (file/open-read path)
    (let loop ((gen (pem-read-gen (file-char-generator file))))
      (match (gen) with
	(maybe:yes (:tuple desc ber))
	-> (match desc with
	     "RSA PRIVATE KEY" -> (skey:rsa (decode-rsa-skey (ber->asn1 ber)))
	     "PRIVATE KEY"     -> (decode-skey (ber->asn1 ber))
	     "EC PARAMETERS"   -> (loop gen) ;; skip
	     "EC PRIVATE KEY"  -> (decode-skey (ber->asn1 ber))
	     _                 -> (raise (:SIG/UnexpectedPEM desc))
	     )
	(maybe:no)
	-> (raise (:SIG/NoPEMFound path))
	))))

(datatype skey
  (:rsa {n=big e=int d=big p=big q=big dP=big dQ=big qInv=big})
  (:ed25519 string)
;; ED448
;;  (:ed448 string)
  (:p256 string)
  (:p384 string)
  )

(define decode-pkcs8
  (ber:SEQUENCE
   ((ber:INTEGER 0) (ber:SEQUENCE ((ber:OID oid) (ber:NULL)))
    (ber:STRING (asn1string:OCTET) encapsulated)))
  -> (:tuple oid encapsulated)
  (ber:SEQUENCE
   ((ber:INTEGER 0) (ber:SEQUENCE ((ber:OID oid))) ;; note: no NULL
    (ber:STRING (asn1string:OCTET) encapsulated)))
  -> (:tuple oid encapsulated)
  (ber:SEQUENCE
   ((ber:INTEGER 1)
    (ber:STRING (asn1string:OCTET) privateKey)
    (ber:CONTEXT 0 ((ber:OID oid)))
    . _))
  -> (:tuple oid privateKey)
  ;; PKCS#8 wrapping an RFC 5915 EC key, as `openssl req -newkey ec` writes:
  ;;   the algorithm is id-ecPublicKey with the curve as its parameter, and
  ;;   the inner ECPrivateKey leaves out its own [0] parameters.
  (ber:SEQUENCE
   ((ber:INTEGER 0)
    (ber:SEQUENCE ((ber:OID (1 2 840 10045 2 1)) (ber:OID curve)))
    (ber:STRING (asn1string:OCTET) encapsulated)))
  -> (match (ber->asn1 encapsulated) with
       (ber:SEQUENCE ((ber:INTEGER 1) (ber:STRING (asn1string:OCTET) privateKey) . _))
       -> (:tuple curve privateKey)
       x -> (raise (:SIG/UnexpectedASN1 x)))
  x -> (raise (:SIG/ExpectedPKCS8 x))
  )

;; https://tools.ietf.org/html/draft-ietf-curdle-pkix-10
;; XXX need to handle attributes & public key...
(define decode-eddsa-skey
  (ber:STRING (asn1string:OCTET) key) -> key
  x -> (raise (:SIG/UnexpectedASN1 x))
  )

;; RFC 5915
;; ECPrivateKey ::= SEQUENCE {
;;   version        INTEGER { ecPrivkeyVer1(1) } (ecPrivkeyVer1),
;;   privateKey     OCTET STRING,
;;   parameters [0] ECParameters {{ NamedCurve }} OPTIONAL,
;;   publicKey  [1] BIT STRING OPTIONAL
;; }

(define (decode-skey asn1)
  (let (((oid encapsulated) (decode-pkcs8 asn1)))
    (match oid with
      (1 2 840 113549 1 1 1) -> (skey:rsa (decode-rsa-skey (ber->asn1 encapsulated)))
      (1 3 101 112)          -> (skey:ed25519 (decode-eddsa-skey (ber->asn1 encapsulated)))
;; ED448
;;      (1 3 101 113)          -> (skey:ed448 (decode-eddsa-skey (ber->asn1 encapsulated)))
      (1 2 840 10045 3 1 7)  -> (skey:p256 encapsulated) ;; not encapsulated
      (1 3 132 0 34)         -> (skey:p384 encapsulated) ;; secp384r1, likewise
      _                      -> (raise (:SIG/UnsupportedPrivateKey oid))
      )))

(define decode-rsa-skey
  (ber:SEQUENCE
   ((ber:INTEGER 0)        ;; version
    (ber:BINTEGER modulus) ;; n
    (ber:INTEGER  pub-exp) ;; e
    (ber:BINTEGER pri-exp) ;; d
    (ber:BINTEGER prime1)  ;; p
    (ber:BINTEGER prime2)  ;; q
    (ber:BINTEGER exp1)    ;; d mod (p-1)
    (ber:BINTEGER exp2)    ;; d mod (q-1)
    (ber:BINTEGER qInv)    ;; qInv mod p
    . other-prime-info     ;; optional (for multi-prime RSA)
    )) -> {n    = (b256->big modulus)
           e    = pub-exp
           d    = (b256->big pri-exp)
           p    = (b256->big prime1)
           q    = (b256->big prime2)
           dP   = (b256->big exp1)
           dQ   = (b256->big exp2)
           qInv = (b256->big qInv)
           }
   val -> (raise (:SIG/InvalidKey (ber-repr val)))
   )

;; 9.2 EMSA-PKCS1-v1_5, for any hash: <hash-oid> names the hash
;;  that made <digest> (e.g. 2.16.840.1.101.3.4.2.1 for sha256).
(define (emsa-pkcs1-v1_5 digest hash-oid mlen)
  (let ((asn1 (ber:SEQUENCE
               (list
                (ber:SEQUENCE
                 (list (ber:OID hash-oid)
                       (ber:NULL)))
                (ber:STRING (asn1string:OCTET) digest))))
        (T (asn1->ber asn1))
        (tlen (string-length T)))
    (when (< mlen (+ 11 tlen))
      (raise (:SIG/MlenTooShort mlen)))
    (let ((PS (format (repeat (- mlen tlen 3) "\xff"))))
      (string-append "\x00\x01" PS "\x00" T))))

;; assumes sha256
(define (pad-and-annotate digest mlen)
  (when (not (= (string-length digest) 32))
    (raise (:SIG/DigestWrongSize digest)))
  (emsa-pkcs1-v1_5 digest '(2 16 840 1 101 3 4 2 1) mlen))

;; 4.1 integer to octet string
(define (I2OSP n len)
  (let ((r (big->u256 n))
        (rlen (string-length r)))
    (match (int-cmp rlen len) with
      (cmp:<) -> (format (repeat (- len rlen) "\x00") r)
      (cmp:=) -> r
      (cmp:>) -> (raise (:SIG/IntegerTooLarge n))
      )))

;; 4.2 octet-string to integer
(define (OS2IP s)
  (u256->big s))

(define (big/nbytes n)
  (let (((q r) (divmod (big->bits n) 8)))
    (if (= r 0) q (+ q 1))))

;; 5.2.1 RSASP1

;; (define (RSASP1 skey m)
;;   (let ((m1 (big-exp-mod m skey.dP skey.p))
;;         (m2 (big-exp-mod m skey.dQ skey.q))
;;         (h (big-mod (big-mul skey.qInv (big-sub m1 m2)) skey.p)))
;;     (big-add m2 (big-mul skey.q h))))

;; This version uses the translated version of BearSSL's constant-time i31 code.

(define (RSASP1 skey m)
  (i31/rsa-crt m skey))

;; 8.2.1
(define (rsa-sign skey msg)
  (let ((H (sha256 msg))
        (nbytes (big/nbytes skey.n))
        (padded (pad-and-annotate H nbytes))
        (s (big-exp-mod (b256->big padded) skey.d skey.n)))
    ;; (printf " --- sign ---\n")
    ;; (printf "digest " (string->hex H) "\n")
    ;; (printf "nbytes " (int nbytes) "\n")
    (I2OSP s nbytes)
    ))

;; 8.2.2, for any hash.  <hash> is the hash function, <hash-oid> its OID.
(define (rsa-verify-hash n e M S hash hash-oid)
  (let ((nbytes (big/nbytes n))
        (Slen (string-length S)))
    (when (not (= nbytes Slen))
      (raise (:SIG/SigWrongSize nbytes Slen)))
    (let ((EM0 (I2OSP (big-exp-mod (OS2IP S) e n) nbytes))
          (EM1 (emsa-pkcs1-v1_5 (hash M) hash-oid nbytes)))
      (string=? EM0 EM1))))

;; 8.2.2, with sha256.
(define (rsa-verify n e M S)
  (rsa-verify-hash n e M S sha256 '(2 16 840 1 101 3 4 2 1)))

(define (xor-strings a b)
  (when (not (= (string-length a) (string-length b)))
    (raise (:SIG/XorStringUnequalLength a b)))
  (let ((result (make-string (string-length a))))
    (for-range i (string-length a)
      (string-set!
       result i
       (int->char
        (logxor (char->int (string-ref a i))
                (char->int (string-ref b i))))))
    result))

;; 9.1.1
(define (emsa-pss RNG hash sLen)

  (define (MGF1 seed maskLen)
    (let ((T ""))
      (for-range i (how-many maskLen hash.size)
        (set! T (string-append
                 T
                 (hash.oneshot
                  (string-append
                   seed
                   (I2OSP (int->big i) 4))))))
      (substring T 0 maskLen)
      ))

  (define (encode M emBits)
    (let ((emLen (how-many emBits 8))
          (emExtra (- (* emLen 8) emBits))
          (eight-zeros (format (repeat 8 "\x00")))
          (PS (format (repeat (- emLen sLen hash.size 2) "\x00")))
          (mHash (hash.oneshot M))
          (salt (RNG sLen))
          (M0 (string-append eight-zeros mHash salt))
          (H (hash.oneshot M0))
          (DB (string-append PS "\x01" salt))
          (dbMask (MGF1 H (- emLen hash.size 1)))
          (maskedDB (xor-strings DB dbMask))
          )
      ;; XXX this probably needs to go _before_ we do all the work.
      (when (< emLen (+ hash.size sLen 2))
        (raise (:SIG/EncodingError)))
      ;; step 11: set some of the leftmost bits of maskedDB to zero.
      ;; [or, can we just enforce bits are multiples of 8?]
      ;; clear the leftmost emExtra bits.
      (string-set! maskedDB 0
                   (int->char (logand (>> #xff emExtra)
                                      (char->int (string-ref maskedDB 0)))))
      (string-append maskedDB H "\xbc")
      ))
  ;; body of esma-pss
  ;; interface
  {encode=encode}
  )

;; 8.1.1
(define (rsassa-pss-sign skey msg hash RNG)
  (let ((PSS (emsa-pss RNG hash hash.size))
        (modbits (big->bits skey.n))
        (EM (PSS.encode msg (- modbits 1)))
        (m (OS2IP EM))
        ;;(s (big-exp-mod m skey.d skey.n))
        (s (RSASP1 skey m))
        (nbytes (big/nbytes skey.n)))
    (I2OSP s nbytes)
    ))


;; B.2.1 MGF1
(define (mgf1 hash seed maskLen)
  (let ((parts (list:nil)))
    (for-range i (how-many maskLen hash.size)
      (push! parts (hash.oneshot (string-append seed (I2OSP (int->big i) 4)))))
    (substring (string-concat (reverse parts)) 0 maskLen)))

;; 9.1.2 EMSA-PSS-VERIFY, with the salt length = the hash length
;;  (as TLS 1.3 requires).
(define (emsa-pss-verify M EM emBits hash)
  (let ((hLen hash.size)
        (sLen hash.size)
        (emLen (how-many emBits 8))
        (emExtra (- (* emLen 8) emBits)))
    (if (or (< emLen (+ hLen sLen 2))
            (not (= (string-length EM) emLen))
            (not (= #xbc (char->int (string-ref EM (- emLen 1)))))
            ;; the leftmost emExtra bits of EM must be zero
            (not (= 0 (logand (char->int (string-ref EM 0))
                              (logand #xff (<< #xff (- 8 emExtra)))))))
        #f
        (let ((dbLen (- emLen hLen 1))
              (maskedDB (substring EM 0 dbLen))
              (H (substring EM dbLen (+ dbLen hLen)))
              (DB (xor-strings maskedDB (mgf1 hash H dbLen)))
              (psLen (- emLen hLen sLen 2)))
          (string-set! DB 0 (int->char (logand (>> #xff emExtra) (char->int (string-ref DB 0)))))
          (let loop ((i 0))
            (cond ((< i psLen)
                   (if (= 0 (char->int (string-ref DB i))) (loop (+ i 1)) #f))
                  ((not (= 1 (char->int (string-ref DB psLen)))) #f)
                  (else
                   (let ((salt (substring DB (- dbLen sLen) dbLen))
                         (H1 (hash.oneshot (string-append (format (repeat 8 "\x00"))
                                                          (hash.oneshot M)
                                                          salt))))
                     (string=? H H1)))))))))

;; 8.1.2 RSASSA-PSS-VERIFY
(define (rsassa-pss-verify n e M S hash)
  (let ((nbytes (big/nbytes n))
        (modbits (big->bits n)))
    (if (not (= (string-length S) nbytes))
        #f
        (let ((m (big-exp-mod (OS2IP S) e n))
              (emBits (- modbits 1))
              (emLen (how-many emBits 8)))
          ;; m < n, but it must also fit in emLen bytes.
          (if (> (big->bits m) (* 8 emLen))
              #f
              (emsa-pss-verify M (I2OSP m emLen) emBits hash))))))
