;; -*- Mode: Irken -*-

;; the names doom/tls prints for TLS code points (as in serve's
;;  /status page): GREASE, code points we only name, and unknowns.
;;  (the values are from Chrome's ClientHello.)

(require "lib/basis.scm")
(require "doom/tls/codec.scm")

(printf (join " " (map suite->string (list #x2a2a #x1303 #xc02b #xcca9 #x0035 #x1234))) "\n")
(printf (join " " (map sigalg->string (list #x4a4a #x0905 #x0503 #x9999))) "\n")
(printf (join " " (map named-group->string (list #xcaca #x11ec #x001d #x6399 #x0042))) "\n")
(printf (join " " (map tls-version->string (list #x6a6a #x0304 #x0303))) "\n")
(for-list ext (list (tlsext:other #x5a5a "")
                    (tlsext:other 27 "\x02\x00\x02")
                    (tlsext:other #xfe0d "")
                    (tlsext:other #xca34 "")
                    (tlsext:supported-groups (list #xcaca #x11ec #x001d))
                    (tlsext:client-shares (list {group=#xcaca kex="\x00"})))
  (printf (repr (extension->sexp ext)) "\n"))

;; => grease chacha20-poly1305-sha256 tls12-ecdhe-ecdsa-aes128-gcm-sha256 tls12-ecdhe-ecdsa-chacha20-poly1305 tls12-rsa-aes256-cbc-sha unknown-suite-x1234
;; => grease mldsa65 ecdsa-secp384r1-sha384 unknown-sigalg-x9999
;; => grease x25519mlkem768 x25519 x25519kyber768draft00 unknown-group-x0042
;; => grease tls1.3 tls1.2
;; => (grease 23130 "")
;; => (compress-certificate "020002")
;; => (encrypted-client-hello "")
;; => (other 51764 "")
;; => (supported-groups "grease" "x25519mlkem768" "x25519")
;; => (client-shares (grease "00"))
