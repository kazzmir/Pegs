#lang racket/base

(require "../peg.rkt")

(define p1
  (peg (start s)
       (grammar
         (s (("prefix" x1) $))
         (x1 (("x1") "p1")))))

(define p2
  (peg (start s)
       (grammar
         (s (("f" (bind value x1) "!" eof) value))
         (x1 (("x2") "p2")
             (((foreign p1 x1)) $)))))

(module+ test
  (require rackunit)
  (check-equal? (parse p2 "fx1!") "p1")
  (check-equal? (parse p2 "fx2!") "p2")
  (check-false (parse p2 "fx1"))
  (check-false (parse p2 "fx3!")))
