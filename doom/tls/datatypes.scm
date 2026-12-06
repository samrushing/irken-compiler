;; -*- Mode: Irken -*-

(require "lib/enum.scm")

;; --- record layer ---

(make-enum tls-ctype
  (invalid             0)
  (change-cipher-spec 20)
  (alert              21)
  (hsk                22)
  (appdata            23)
  )

(datatype tls-record
  (:alert tls-alert-level tls-alert-desc)
  (:hsk tls-hsk)
  (:appdata string)
  (:change-cipher-spec)
  (:other int string)
  )

;; --- alerts ---

(make-enum tls-alert-level
  (warning 1)
  (fatal   2)
  )

(make-enum tls-alert-desc
  (close-notify             0)
  (unexpected-message       10)
  (bad-record-mac           20)
  (record-overflow          22)
  (hsk-failure              40)
  (bad-cert                 42)
  (unsupported-cert         43)
  (cert-revoked             44)
  (cert-expired             45)
  (cert-unknown             46)
  (illegal-parameter        47)
  (unknown-ca               48)
  (access-denied            49)
  (decode-error             50)
  (decrypt-error            51)
  (protocol-version         70)
  (insufficient-security    71)
  (internal-error           80)
  (inappropriate-fallback   86)
  (user-canceled            90)
  (missing-extension        109)
  (unsupported-extension    110)
  (unrecognized-name        112)
  (bad-cert-status-response 113)
  (unknown-psk-identity     115)
  (cert-required            116)
  (no-application-protocol  120)
  )

;; --- handshake protocol ---

(make-enum tls-hsk-type
  (client-hello       1)
  (server-hello       2)
  (new-session-ticket 4)
  (end-of-early-data  5)
  (enc-exts           8)
  (cert               11)
  (cert-request       13)
  (cert-verify        15)
  (finished           20)
  (key-update         24)
  (message-hash       254)
  )

(datatype tls-hsk
  (:client-hello {legver=int random=string sessid=string suites=(list int) exts=(list tlsext)})
  (:server-hello {legver=int random=string sessid=string suite=int exts=(list tlsext)})
  (:enc-exts (list tlsext))
  (:cert (list string))   ;; the DER of each certificate, leaf first
  (:cert-request)
  (:cert-verify int string) ;; signature scheme, signature
  (:new-session-ticket)
  (:finished string) ;; verify-data
  (:key-update bool)
  (:other string)
  )

;; --- extensions ---

(make-enum tlsext-type
  (server-name            0)  ;; RFC 6066
  (maxfraglen             1)  ;; RFC 6066
  (status-request         5)  ;; RFC 6066
  (supported-groups       10) ;; RFC 4492, 7919
  (sigalgs                13) ;; [[this document]]
  (use-srtp               14) ;; RFC 5764
  (heartbeat              15) ;; RFC 6520
  (alpn                   16) ;; RFC 7301
  (signed-cert-timestamp  18) ;; RFC 6962
  (client-cert-type       19) ;; RFC 7250
  (server-cert-type       20) ;; RFC 7250
  (padding                21) ;; RFC 7685
  (pre-shared-key         41) ;; [[this document]]
  (early-data             42) ;; [[this document]]
  (supported-versions     43) ;; [[this document]]
  (cookie                 44) ;; [[this document]]
  (psk-kex-modes          45) ;; [[this document]]
  (cert-authorities       47) ;; [[this document]]
  (oid-filters            48) ;; [[this document]]
  (post-hsk-auth          49) ;; [[this document]]
  (sigalgs-cert           50) ;; [[this document]]
  (key-share              51) ;; [[this document]]
  ;; the rest only have names here, for printing a ClientHello.
  (ec-point-formats       11)    ;; RFC 8422 (TLS 1.2)
  (status-request-v2      17)    ;; RFC 6961
  (encrypt-then-mac       22)    ;; RFC 7366 (TLS 1.2)
  (extended-master-secret 23)    ;; RFC 7627 (TLS 1.2)
  (compress-certificate   27)    ;; RFC 8879
  (record-size-limit      28)    ;; RFC 8449
  (delegated-credential   34)    ;; RFC 9345
  (session-ticket         35)    ;; RFC 5077 (TLS 1.2)
  (quic-transport-params  57)    ;; RFC 9000
  (application-settings   #x44cd) ;; ALPS (Chrome; was #x4469)
  (encrypted-client-hello #xfe0d) ;; draft-ietf-tls-esni
  (renegotiation-info     #xff01) ;; RFC 5746 (TLS 1.2)
  )

;; GREASE (RFC 8701): reserved values like #x0a0a and #x1a1a that
;;  clients put among the real ones, to keep servers honest about
;;  ignoring what they don't know.
(define (grease? v)
  (and (= (logand v #x0f0f) #x0a0a)
       (= (>> v 8) (logand v #xff))))

;; a code point as a string: its name, "grease", or <kind>-x<hex>.
(define (code->string v kind lookup)
  (match (lookup v) with
    (maybe:yes name) -> name
    (maybe:no)       -> (if (grease? v)
                            "grease"
                            (format kind "-x" (zpad 4 (hex v))))))

(datatype tlsext
  (:server-names (list string))
  (:supported-groups (list int))
  (:sigalgs (list int))
  (:supported-versions (list int))
  (:psk-kex-modes (list int))
  (:sigalgs-cert (list int))
  (:client-shares (list {group=int kex=string}))
  (:key-share {group=int kex=string})
  (:hrr-key-share int)
  (:padding int)
  (:alpn (list string))
  (:maxfraglen int) ;; this could be an enum to clamp to 1..4
  (:other int string)
  )

(define tlsext->name
  (tlsext:server-names _)       -> 'server-names
  (tlsext:supported-groups _)   -> 'supported-groups
  (tlsext:sigalgs _)            -> 'sigalgs
  (tlsext:supported-versions _) -> 'supported-versions
  (tlsext:psk-kex-modes _)      -> 'psk-kex-modes
  (tlsext:sigalgs-cert _)       -> 'sigalgs-cert
  (tlsext:client-shares _)      -> 'client-shares
  (tlsext:key-share _)          -> 'key-share
  (tlsext:hrr-key-share _)      -> 'hrr-key-share
  (tlsext:padding _)            -> 'padding
  (tlsext:alpn _)               -> 'alpn
  (tlsext:maxfraglen _)         -> 'maxfraglen
  (tlsext:other _ _)            -> 'other
  )

(define find-extension
  name ()
  -> (maybe:no)
  name (ext . exts)
  -> (if (eq? name (tlsext->name ext))
         (maybe:yes ext)
         (find-extension name exts)))

;; --- signature algorithms ---

(make-enum sigalg
  (rsa-pkcs1-sha256       #x0401)
  (rsa-pkcs1-sha384       #x0501)
  (rsa-pkcs1-sha512       #x0601)
  (ecdsa-secp256r1-sha256 #x0403)
  (ecdsa-secp384r1-sha384 #x0503)
  (ecdsa-secp521r1-sha512 #x0603)
  (rsa-pss-rsae-sha256    #x0804)
  (rsa-pss-rsae-sha384    #x0805)
  (rsa-pss-rsae-sha512    #x0806)
  (ed25519                #x0807)
  (ed448                  #x0808)
  (rsa-pss-pss-sha256     #x0809)
  (rsa-pss-pss-sha384     #x080a)
  (rsa-pss-pss-sha512     #x080b)
  (rsa-pkcs1-sha1         #x0201)
  (ecdsa-sha1             #x0203)
  ;; FIPS 204 (draft-ietf-tls-mldsa): post-quantum.  names only, for now.
  (mldsa44                #x0904)
  (mldsa65                #x0905)
  (mldsa87                #x0906)
  ;; RFC 8734
  (ecdsa-brainpoolP256r1tls13-sha256 #x081a)
  (ecdsa-brainpoolP384r1tls13-sha384 #x081b)
  (ecdsa-brainpoolP512r1tls13-sha512 #x081c)
  )

(define (sigalg->string alg)
  (code->string
   alg "unknown-sigalg"
   (lambda (v)
     (match (alist/lookup sigalg-rev-alist v) with
       (maybe:yes name) -> (maybe:yes (format (sym (sigalg->name name))))
       (maybe:no)       -> (maybe:no)))))

;; --- cipher suites ---

(make-enum cipher-suite
  (aes-128-gcm-sha256       #x1301)
  (aes-256-gcm-sha384       #x1302)
  (chacha20-poly1305-sha256 #x1303)
  (aes-128-ccm-sha256       #x1304)
  (aes-128-ccm-8-sha256     #x1305)
  )

;; TLS 1.2 suites, which clients still offer: names only.
(define tls12-suite-name
  #xc02b -> (maybe:yes "tls12-ecdhe-ecdsa-aes128-gcm-sha256")
  #xc02c -> (maybe:yes "tls12-ecdhe-ecdsa-aes256-gcm-sha384")
  #xc02f -> (maybe:yes "tls12-ecdhe-rsa-aes128-gcm-sha256")
  #xc030 -> (maybe:yes "tls12-ecdhe-rsa-aes256-gcm-sha384")
  #xcca8 -> (maybe:yes "tls12-ecdhe-rsa-chacha20-poly1305")
  #xcca9 -> (maybe:yes "tls12-ecdhe-ecdsa-chacha20-poly1305")
  #xc009 -> (maybe:yes "tls12-ecdhe-ecdsa-aes128-cbc-sha")
  #xc00a -> (maybe:yes "tls12-ecdhe-ecdsa-aes256-cbc-sha")
  #xc013 -> (maybe:yes "tls12-ecdhe-rsa-aes128-cbc-sha")
  #xc014 -> (maybe:yes "tls12-ecdhe-rsa-aes256-cbc-sha")
  #x009c -> (maybe:yes "tls12-rsa-aes128-gcm-sha256")
  #x009d -> (maybe:yes "tls12-rsa-aes256-gcm-sha384")
  #x002f -> (maybe:yes "tls12-rsa-aes128-cbc-sha")
  #x0035 -> (maybe:yes "tls12-rsa-aes256-cbc-sha")
  #x000a -> (maybe:yes "tls12-rsa-3des-ede-cbc-sha")
  #x00ff -> (maybe:yes "tls12-empty-renegotiation-info-scsv")
  _      -> (maybe:no))

(define (suite->string val)
  (code->string
   val "unknown-suite"
   (lambda (v)
     (match (alist/lookup cipher-suite-rev-alist v) with
       (maybe:yes name) -> (maybe:yes (format (sym (cipher-suite->name name))))
       (maybe:no)       -> (tls12-suite-name v)))))

;; --- key exchange ---

(make-enum named-group
  ;; Elliptic Curve Groups (ECDHE)
  (secp256r1 #x0017)
  (secp384r1 #x0018)
  (secp521r1 #x0019)
  (x25519    #x001D)
  (x448      #x001E)
  ;; Finite Field Groups (DHE)
  (ffdhe2048 #x0100)
  (ffdhe3072 #x0101)
  (ffdhe4096 #x0102)
  (ffdhe6144 #x0103)
  (ffdhe8192 #x0104)
  ;; Hybrid (draft-ietf-tls-ecdhe-mlkem)
  (secp256r1mlkem768 #x11EB)
  (x25519mlkem768    #x11EC)
  (secp384r1mlkem1024 #x11ED)
  ;; ML-KEM alone (draft-ietf-tls-mlkem)
  (mlkem512  #x0200)
  (mlkem768  #x0201)
  (mlkem1024 #x0202)
  ;; the pre-standard Kyber hybrid (Chrome 124-130)
  (x25519kyber768draft00 #x6399)
  )

(define (named-group->string g)
  (code->string
   g "unknown-group"
   (lambda (v)
     (match (alist/lookup named-group-rev-alist v) with
       (maybe:yes name) -> (maybe:yes (format (sym (named-group->name name))))
       (maybe:no)       -> (maybe:no)))))

(define tls-version->string
  #x0304 -> "tls1.3"
  #x0303 -> "tls1.2"
  #x0302 -> "tls1.1"
  #x0301 -> "tls1.0"
  v      -> (code->string v "unknown-version" (lambda (v) (maybe:no))))

;; --- state machine ---

(datatype tls-state
  (:start)
  (:rcvch)
  (:negot)
  (:wfini)
  (:cnctd)
  (:closed)
  )

(define tls-state->name
  (tls-state:start)  -> 'start
  (tls-state:rcvch)  -> 'received-client-hello
  (tls-state:negot)  -> 'negotiated
  (tls-state:wfini)  -> 'wait-finished
  (tls-state:cnctd)  -> 'connected
  (tls-state:closed) -> 'closed
  )
