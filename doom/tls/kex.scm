;; -*- Mode: Irken -*-

(require "doom/tls/datatypes.scm")
(require "lib/crypto/dh.scm")
(require "lib/crypto/sodium.scm")
(require "lib/asn1/ber.scm")
(require "lib/crypto/p256.scm")
(require "lib/crypto/p384.scm")
(require "lib/crypto/mlkem.scm")
(require "lib/urandom.scm")

;;(require "lib/crypto/decaf.scm")

;; a key exchange is used two ways.  a client calls (gen), sends
;;  (get-pub), and gets the secret from the server's share with
;;  (gen-shared share).  a server calls (accept client-share) ->
;;  {pub secret}: its own share, and the secret.  for Diffie-Hellman
;;  that's just the client's steps, but for a KEM the server's share
;;  depends on the client's.

(define (dh-accept gen get-pub gen-shared)
  (lambda (share)
    (gen)
    (let ((secret (gen-shared share)))
      {pub=(get-pub) secret=secret})))

(define (bad-share group)
  (raise (:TLS/Alert (tls-alert-desc:illegal-parameter) (format "bad " group " key share"))))

(define (make-x25519-kex)
  (let ((key {sk="" pk=""}))
    (define (gen)
      (set! key (x25519-gen-key)))
    (define (get-pub) key.pk)
    (define (gen-shared pk1)
      (when (not (= 32 (string-length pk1)))
        (bad-share "x25519"))
      (x25519-gen-shared-key key.sk pk1))
    {gen=gen get-pub=get-pub gen-shared=gen-shared accept=(dh-accept gen get-pub gen-shared)
     size=32 group=(named-group:x25519)}
    ))

;; secp256r1 (rfc8446 4.2.8.2): the key share is an uncompressed point,
;;  04 || x || y, and the shared secret is the x coordinate.  (postgres
;;  before version 18 offers only this.)
(define (make-p256-kex)
  (let ((sk "")
        (pk ""))
    (define (gen)
      (set! sk (p256-make-key (urandom-make)))
      (set! pk (p256-public-key sk)))
    (define (get-pub) pk)
    (define (gen-shared pk1)
      (match (p256-ecdh sk pk1) with
        (maybe:yes secret) -> secret
        (maybe:no) -> (raise (:TLS/Alert (tls-alert-desc:illegal-parameter) "bad secp256r1 key share"))))
    {gen=gen get-pub=get-pub gen-shared=gen-shared accept=(dh-accept gen get-pub gen-shared)
     size=65 group=(named-group:secp256r1)}
    ))

;; secp384r1: the same, with 97-byte points and a 48-byte secret.
(define (make-p384-kex)
  (let ((sk "")
        (pk ""))
    (define (gen)
      (set! sk (p384-make-key (urandom-make)))
      (set! pk (p384-public-key sk)))
    (define (get-pub) pk)
    (define (gen-shared pk1)
      (match (p384-ecdh sk pk1) with
        (maybe:yes secret) -> secret
        (maybe:no) -> (raise (:TLS/Alert (tls-alert-desc:illegal-parameter) "bad secp384r1 key share"))))
    {gen=gen get-pub=get-pub gen-shared=gen-shared accept=(dh-accept gen get-pub gen-shared)
     size=97 group=(named-group:secp384r1)}
    ))

;; X25519MLKEM768 (draft-ietf-tls-ecdhe-mlkem): ML-KEM-768 and X25519
;;  together, so the secret stays safe if either one is broken.  in
;;  each share and in the secret, the ML-KEM part comes first:
;;   client share: ML-KEM encapsulation key (1184) || X25519 key (32)
;;   server share: ML-KEM ciphertext (1088) || X25519 key (32)
;;   secret:       ML-KEM secret (32) || X25519 secret (32)
(define (make-x25519mlkem768-kex)
  (let ((x {sk="" pk=""})
        (kem {pk="" sk=""}))
    (define (split share kem-size)
      (if (= (string-length share) (+ kem-size 32))
          (:tuple (substring share 0 kem-size)
                  (substring share kem-size (+ kem-size 32)))
          (bad-share "X25519MLKEM768")))
    (define (x25519-secret pk)
      (try
       (x25519-gen-shared-key x.sk pk)
       except
       (:Sodium/APIFail _) -> (bad-share "X25519MLKEM768")))
    ;; the client side
    (define (gen)
      (set! x (x25519-gen-key))
      (set! kem (mlkem768-keypair)))
    (define (get-pub)
      (string-append kem.pk x.pk))
    (define (gen-shared server-share)
      (let (((ct xpk) (split server-share mlkem768-ct-size)))
        (match (mlkem768-dec ct kem.sk) with
          (maybe:yes ss) -> (string-append ss (x25519-secret xpk))
          (maybe:no) -> (bad-share "X25519MLKEM768"))))
    ;; the server side
    (define (accept client-share)
      (let (((ek xpk) (split client-share mlkem768-pk-size)))
        (set! x (x25519-gen-key))
        (match (mlkem768-enc ek) with
          (maybe:yes r)
          -> {pub=(string-append r.ct x.pk)
              secret=(string-append r.ss (x25519-secret xpk))}
          (maybe:no) -> (bad-share "X25519MLKEM768"))))
    {gen=gen get-pub=get-pub gen-shared=gen-shared accept=accept
     size=1216 group=(named-group:x25519mlkem768)}
    ))

;; ED448
;; (define (make-x448-kex)
;;   (let ((key {sk="" pk=""}))
;;     (define (gen)
;;       (set! key (x448-gen-key)))
;;     (define (get-pub) key.pk)
;;     (define (gen-shared pk1)
;;       (x448-gen-shared-key key.sk pk1))
;;     {gen=gen get-pub=get-pub gen-shared=gen-shared size=56 group=(named-group:x448)}
;;     ))

(define make-kex
  (named-group:x25519)    -> (make-x25519-kex)
  (named-group:secp256r1) -> (make-p256-kex)
  (named-group:secp384r1) -> (make-p384-kex)
  (named-group:x25519mlkem768) -> (make-x25519mlkem768-kex)
;; ED448
;;  (named-group:x448)   -> (make-x448-kex)
  group                -> (raise (:TLS/Fatal (tls-alert-desc:hsk-failure) "no shared kex"))
  )
