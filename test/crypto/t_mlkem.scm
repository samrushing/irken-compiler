;; -*- Mode: Irken -*-

;; ML-KEM-768 (lib/crypto/mlkem.scm, libsodium) and the X25519MLKEM768
;;  TLS key exchange (doom/tls/kex.scm).  the expected values come from
;;  another implementation, python's cryptography package (OpenSSL 3.5):
;;  the public key for a seed, the secret it decapsulates from our
;;  ciphertext, and a ciphertext it made for us.

;; skip: b -- doom/tls/kex.scm needs include/p256's C, which the VM can't link.

(require "lib/basis.scm")
(require "lib/codecs/hex.scm")
(require "lib/crypto/sodium.scm")
(require "lib/crypto/mlkem.scm")
(require "doom/tls/kex.scm")

(define (show-maybe m)
  (match m with
    (maybe:yes _) -> "yes"
    (maybe:no)    -> "no"))

(define seed (list->string (map int->char (range 64))))  ;; 00 01 .. 3f
(define m (list->string (n-of 32 #\U)))

;; made by python for the key above.
(define py-ct
  (hex->string
   (string-concat
    (list
   "7edc318d0b66cf68fbb52a7eaeaf5715e5448d10da3b9f59fda3846d440a2ba1"
   "9535a82d968239842e4b1bb64dcf80ace2d87f7baad2cae770a3b431670a3807"
   "3383c673980d6152d1bfcc1136197fbb4e83c1cde26a4c1af94dc86131d1a158"
   "9d6d3476269d562fefd4f4775e347358d3310ce8cf75f8bf7f49e0d61a6d952c"
   "6c0f3a888c729b9e52eadeb8b8dd473bc47e2ffa7ff3af44e39bc4e4ddc54a27"
   "9d4ec768482fb620639d49a6a11d70fb65ec5d795b1a30bdf1cd2acbbf63aade"
   "5bb7f345ea472fe5112e2bb38e6d6678a7e50830585ee99d8e4cef7b6325249e"
   "43f050b8aa9ecd303e14b9fbbed88558aeedc85555632e981054d732ea73877f"
   "89409f1bc9a9c4e248700885bfbeeba01a74622848edeecc718c332a87c09d8a"
   "7f2fc739d077908004ab3a60fe6cdc4327ae8356700677eff31473699f4ef843"
   "e5a27e3772af8d00e6d7956ca0be5277ffce4d8f558d02d907548adbe3006ecc"
   "f2c4718357e5aab1cd4bd1d95c9115e07a9ef8185c94945c8e6bafbec224a72a"
   "f064f1ccfeb6029c54fbdd696ed1be1d2b1bd5d369dbc3c458196906ef5713d2"
   "7a48bd1c6489b75f9780966239715e7858ebbe834bf1aa99f7192cb111c4238b"
   "480ef35d0b6a5b567a5754cb45e156e0b91419fe83375a678acd49347267099a"
   "495c12054d75304cc889e971b358f015e5715136edf8d7bb5f4e221296d369ee"
   "043d7f4e24b01bf14e4e7a2abd54c4fa56b95fe33a9ef6935d6a6bf0e58829f6"
   "30a4196df1d6e7e7526323f7b9f55fd1962265c92162fdb9d7db72ddf10fa17a"
   "264ea61702c1a80c7e20850741793f3780d9d5cb351ec67912a2bc4e90755a3d"
   "999d3d7019cd5933702fc7fa1a7cec199d9864d1952a4452ea9d4ca965638302"
   "068aa50741c0e18bd73bdeef796fc6e08db20e0774f93fc28953cb6aa4558366"
   "302c974dcb61d0c3170fbc52087e84e8b18e0203a851d6cad00833f90004b494"
   "ca3f3f1f0700055a3fbbb98acaa77e2bc337d3f163eb85973d8dbd3825a05af4"
   "3ccf89882ad69ead286bea3e11940a5e2ac97ffed319765fa7345b24475940b2"
   "a4fc4a39dda524e7394976a6e4e622408890a5385618b6d12a3d0dee4656f9a3"
   "3b5b84db0f95e948e4d269d73d81c3304595ef365374487bb972f92ccca7f855"
   "17226af8bafda51ccbfd7e336aba5ac2dc8fe11e993bdf239a539410ab151894"
   "751bc742582d9fecd15036609f6a50ad0bc30208908030d7803d927516ccc57b"
   "05dfbcff0f2b6c7f15228c2df27b621b41a8508fdd7eee2e780f0509a8c01f82"
   "e3b2827c638682285c573092fdec10bc2b4d51adfdaf9d0608b822a17ec60731"
   "08a7fcd31aea5bb1d24aeb1e911c2c3f6dd86c7fdf2fead04e3a5231b1bc3bb1"
   "ddbd7b51f6687db5739e9acb0b3416b6d7ca101dfddbf75a368eb350272db924"
   "e13053fc2acc8b666363e0ac6d7e877efccceefd63049045f1ac120872a9f686"
   "3ea9f99c709acec5345573e51d7c1637cb5f17bfc2f73d82cc131fee46249528"
     ))))

(let ((kp (mlkem768-seed-keypair seed)))
  (printf (string->hex (sha256 kp.pk)) "\n")
  (match (mlkem768-enc-deterministic kp.pk m) with
    (maybe:yes r)
    -> (begin
         (printf (string->hex (sha256 r.ct)) "\n")
         (printf (string->hex r.ss) "\n")
         ;; we decapsulate our own to the same secret
         (match (mlkem768-dec r.ct kp.sk) with
           (maybe:yes ss) -> (printf (bool (string=? ss r.ss)) "\n")
           (maybe:no) -> (printf "no\n"))
         ;; and a changed one to another (implicit rejection)
         (let ((bad (copy-string r.ct (string-length r.ct))))
           (string-set! bad 100 (int->char (logxor 1 (char->int (string-ref bad 100)))))
           (match (mlkem768-dec bad kp.sk) with
             (maybe:yes ss) -> (printf (bool (string=? ss r.ss)) "\n")
             (maybe:no) -> (printf "no\n"))))
    (maybe:no) -> (printf "no\n"))
  (match (mlkem768-dec py-ct kp.sk) with
    (maybe:yes ss) -> (printf (string->hex ss) "\n")
    (maybe:no) -> (printf "no\n"))
  ;; refused: a key of the wrong size, and one with a coefficient >= q
  ;;  (FIPS 203's modulus check).
  (printf (show-maybe (mlkem768-enc (substring kp.pk 0 1183))) " ")
  (let ((bad (copy-string kp.pk (string-length kp.pk))))
    (string-set! bad 0 (int->char #xff))
    (string-set! bad 1 (int->char (logior #x0f (char->int (string-ref bad 1)))))
    (printf (show-maybe (mlkem768-enc bad)) " ")
    (printf (show-maybe (mlkem768-dec "short" kp.sk)) "\n")))

;; the TLS key exchange: a client and a server agree.
(let ((client (make-kex (named-group:x25519mlkem768)))
      (server (make-kex (named-group:x25519mlkem768))))
  (client.gen)
  (let ((cpub (client.get-pub))
        (r (server.accept cpub))
        (secret (client.gen-shared r.pub)))
    (printf (int (string-length cpub)) " " (int (string-length r.pub)) " "
            (int (string-length secret)) " " (bool (string=? secret r.secret)) "\n")
    ;; a share of the wrong size is an alert, not a crash.
    (printf (try (begin (server.accept (substring cpub 0 1215)) "accepted")
                 except (:TLS/Alert _ why) -> why)
            "\n")))

;; => 0b7934c83125c788995e2ba6bd761e33046b3e40571be53e023309a29f398cc9
;; => d65dadd2f280a5e4f299691a6cdc0ab5d967fbe72bf8e9bfe7bf9bc477c10285
;; => 4327a43064acce7167da95c4efcc8c611fcef304f31286d00ea143a1205c71d0
;; => #t
;; => #f
;; => d88c1bd816585a8f5d677be6b7f16fe4e0aa81a48bfbe1a69248a10d26c55a1a
;; => no no no
;; => 1216 1120 64 #t
;; => bad X25519MLKEM768 key share
