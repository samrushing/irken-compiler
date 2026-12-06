;; -*- Mode: Irken -*-

;; a function variable assigned with set! must be called through its
;;  current value: the native backends used to jump straight to the
;;  function it was defined as.  (irken-h2d's *dnscache* placeholder,
;;  replaced at startup, kept answering "".)

(require "lib/basis.scm")

(define (cache addr) "")
(define (show addr) (printf "[" (cache addr) "]\n"))

;; a self tail call, too: after the set!, (countdown n) means the new one.
(define (countdown n)
  (if (= n 0) "old" (countdown (- n 1))))
(define (countdown2 n) "new")

(show "1.2.3.4")
(set! cache (lambda (addr) (format "name-of-" addr)))
(show "1.2.3.4")
(printf (countdown 3) "\n")
(let ((old countdown))
  (set! countdown countdown2)
  (printf (old 3) "\n"))

;; => []
;; => [name-of-1.2.3.4]
;; => old
;; => new
