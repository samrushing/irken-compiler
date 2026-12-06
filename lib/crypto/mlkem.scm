;; -*- Mode: Irken -*-

;; ML-KEM-768 (FIPS 203), from libsodium (1.0.22 or later).
;;
;; the interface, ffi/sodium_mlkem_ffi.scm, isn't in the repository:
;;  the bootstrap generates it (util/gen_ffis.py), if libsodium is new
;;  enough.
;;
;; keys, ciphertexts and secrets are strings.  libsodium reads its
;;  arguments at fixed sizes, so every length is checked here first.

(require-ffi 'sodium_mlkem)

(define mlkem768-pk-size crypto_kem_mlkem768_PUBLICKEYBYTES)   ;; 1184
(define mlkem768-sk-size crypto_kem_mlkem768_SECRETKEYBYTES)   ;; 2400
(define mlkem768-ct-size crypto_kem_mlkem768_CIPHERTEXTBYTES)  ;; 1088
(define mlkem768-ss-size crypto_kem_mlkem768_SHAREDSECRETBYTES) ;; 32
(define mlkem768-seed-size crypto_kem_mlkem768_SEEDBYTES)      ;; 64

(define (mlkem-u8* s)
  (%c-cast uchar (%string->cref #f s)))

;; sodium_init() picks the fastest implementations; it's safe to call
;;  more than once.
(define mlkem-init
  (let ((done #f))
    (lambda ()
      (when (not done)
        (when (< (sodium_mlkem/sodium_init) 0)
          (raise (:Sodium/APIFail "sodium_init")))
        (set! done #t)))))

(define (mlkem-check what s size)
  (when (not (= (string-length s) size))
    (raise (:MLKEM/BadLength what (string-length s)))))

;; -> {pk sk}: a new key pair.
(define (mlkem768-keypair)
  (mlkem-init)
  (let ((pk (make-string mlkem768-pk-size))
        (sk (make-string mlkem768-sk-size)))
    (when (not (= 0 (sodium_mlkem/crypto_kem_mlkem768_keypair (mlkem-u8* pk) (mlkem-u8* sk))))
      (raise (:Sodium/APIFail "crypto_kem_mlkem768_keypair")))
    {pk=pk sk=sk}))

;; -> {pk sk}: the key pair for a 64-byte seed (d || z).
(define (mlkem768-seed-keypair seed)
  (mlkem-init)
  (mlkem-check "seed" seed mlkem768-seed-size)
  (let ((pk (make-string mlkem768-pk-size))
        (sk (make-string mlkem768-sk-size)))
    (when (not (= 0 (sodium_mlkem/crypto_kem_mlkem768_seed_keypair
                     (mlkem-u8* pk) (mlkem-u8* sk) (mlkem-u8* seed))))
      (raise (:Sodium/APIFail "crypto_kem_mlkem768_seed_keypair")))
    {pk=pk sk=sk}))

;; encapsulate to <pk> -> (maybe {ct ss}).  no if <pk> isn't a valid
;;  encapsulation key (the wrong size, or failing FIPS 203's checks).
(define (mlkem768-enc pk)
  (mlkem-init)
  (if (not (= (string-length pk) mlkem768-pk-size))
      (maybe:no)
      (let ((ct (make-string mlkem768-ct-size))
            (ss (make-string mlkem768-ss-size)))
        (if (= 0 (sodium_mlkem/crypto_kem_mlkem768_enc (mlkem-u8* ct) (mlkem-u8* ss) (mlkem-u8* pk)))
            (maybe:yes {ct=ct ss=ss})
            (maybe:no)))))

;; the same, with the 32-byte randomness <m> given: for tests.
(define (mlkem768-enc-deterministic pk m)
  (mlkem-init)
  (mlkem-check "m" m 32)
  (if (not (= (string-length pk) mlkem768-pk-size))
      (maybe:no)
      (let ((ct (make-string mlkem768-ct-size))
            (ss (make-string mlkem768-ss-size)))
        (if (= 0 (sodium_mlkem/crypto_kem_mlkem768_enc_deterministic
                  (mlkem-u8* ct) (mlkem-u8* ss) (mlkem-u8* pk) (mlkem-u8* m)))
            (maybe:yes {ct=ct ss=ss})
            (maybe:no)))))

;; decapsulate <ct> with <sk> -> (maybe ss).  (ML-KEM rejects
;;  implicitly: a bad ciphertext of the right size gives a random-looking
;;  secret, not an error.)
(define (mlkem768-dec ct sk)
  (mlkem-init)
  (mlkem-check "sk" sk mlkem768-sk-size)
  (if (not (= (string-length ct) mlkem768-ct-size))
      (maybe:no)
      (let ((ss (make-string mlkem768-ss-size)))
        (if (= 0 (sodium_mlkem/crypto_kem_mlkem768_dec (mlkem-u8* ss) (mlkem-u8* ct) (mlkem-u8* sk)))
            (maybe:yes ss)
            (maybe:no)))))
