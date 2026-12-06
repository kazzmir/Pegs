#lang racket/base

(require "../peg.rkt")

(define factorial
  (peg (start s)
       (grammar
         (s (((bind result (apply fac 20)) eof) result))
         ((fac n)
          (((predicate (> n 0)) (bind smaller (apply fac (sub1 n)))
            (predicate (* n smaller))) $)
          (((predicate (zero? n)) "0") 1)))))

(module+ test
  (require rackunit)
  (check-equal? (parse factorial "0") 2432902008176640000)
  (check-false (parse factorial "1"))
  (check-false (parse factorial "00")))
