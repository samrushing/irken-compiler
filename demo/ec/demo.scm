;; -*- Mode: Irken -*-

;; exercise demo/ec/ec.scm: point addition on toy curves, the four ways
;;  of computing kP on P-256 (affine and projective; double-and-add and
;;  a Montgomery ladder), with timings, and an ECDSA signature.

(require "lib/basis.scm")
(require "lib/time.scm")
(require "demo/ec/ec.scm")

(define (get-nano)
  (timespec->nanoseconds
   (clock-gettime CLOCK_REALTIME)))

(defmacro timeit
  (timeit body ...)
  -> (let (($t0 (get-nano))
           ($result (begin body ...))
           ($delta (- (get-nano) $t0)))
       (printf " time: " (int $delta) "ns\n")
       $result))

(set-verbose-gc #f)

;; toy curves, small enough to check by hand.
(printf "-- demo0: y^2 = x^3 + 2x + 3 mod 97\n")
(let ((c0 (make-curve demo0)))
  (let ((P+Q (c0.add (ecp:point (big (I 17)) (big (I 10)))
                     (ecp:point (big (I 95)) (big (I 31))))))
    (printf "P+Q = " (point-repr P+Q) " (affine)\n")
    (let ((P (ecph:point (big (I 17)) (big (I 10)) big/1))
          (Q (ecph:point (big (I 95)) (big (I 31)) big/1))
          (P+Q2 (c0.addh P Q)))
      (printf "    = " (point-repr (c0.toa P+Q2)) " (homogeneous)\n")))
  (let ((P (ecp:point big/3 big/6)))
    (printf "50P = " (point-repr (c0.scalarmult (big (I 50)) P)) "\n")
    (printf "33P = " (point-repr (c0.scalarmult (big (I 33)) P)) "\n")))

(printf "-- demo1: y^2 = x^3 - 3x + 27 mod 43\n")
(let ((c0 (make-curve demo1))
      (P (ecph:point big/1 (big (I 38)) big/1))
      (P2 (c0.addh P P))
      (P3 (c0.addh P2 P)))
  (printf "2P = " (point-repr (c0.toa P2)) "\n"
          "3P = " (point-repr (c0.toa P3)) "\n"))

(printf "-- secp256r1: 2G three ways\n")
(let ((c0 (make-curve secp256r1))
      (gh (ecp->ecph c0.g)))
  (printf "add     " (point-repr (c0.add c0.g c0.g)) "\n")
  (printf "addh    " (point-repr (c0.toa (c0.addh gh gh))) "\n")
  (printf "dbl-rcb " (point-repr (c0.toa (c0.dblp gh))) "\n"))

(printf "-- secp256r1: kG four ways\n")
(let ((c0 (make-curve secp256r1))
      (k (hex->big "cee1c9a2a70d095da48e36c1136b6809114df68f7cfa981c81653b9c27dfdb")))
  (printf "affine double-and-add    ")
  (let ((kP (timeit (c0.scalarmult k c0.g))))
    (printf "  kG = " (point-repr kP) "\n"))
  (printf "affine ladder            ")
  (let ((kP (timeit (c0.monty k c0.g))))
    (printf "  kG = " (point-repr kP) "\n"))
  (printf "projective double-and-add")
  (let ((kP (timeit (c0.scalarmultp k c0.g))))
    (printf "  kG = " (point-repr (c0.toa kP)) "\n"))
  (printf "projective ladder        ")
  (let ((kP (timeit (c0.montyp k c0.g))))
    (printf "  kG = " (point-repr (c0.toa kP)) "\n")))

;; RFC 6979 A.2.5: P-256, SHA-256, message "sample".
(printf "-- ECDSA P-256 (RFC 6979 A.2.5)\n")
(let ((sk (hex->big "C9AFA9D845BA75166B5C215767B1D6934E50C3DB36E89B127B8A622B120F6721"))
      (k (hex->big "A6E3C57DD01ABE90086538398355DD4C3B17AA873382B0F24D6129493D8AAD60"))
      (h (hex->big "af2bdbe1aa9b6ec1e2ade1d694f41fc71a831d0268e9891562113d8a62add1bf"))
      ((r s) (ecdsa-sign secp256r1 sk k h)))
  (printf "r = " (big->hex r) "\n"
          "s = " (big->hex s) "\n"))
