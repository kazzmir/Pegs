#lang racket/base

(require "../peg.rkt")

(module+ test
  (require rackunit)

  (test-case "literal alternatives and prefix matching"
    (define parser
      (peg (start s)
           (grammar
             (s (((do "a")) 'a)
                (("b") 'b)))))
    (check-equal? (parse parser "a") 'a)
    (check-equal? (parse parser "b") 'b)
    (check-equal? (parse parser "ab") 'a)
    (check-false (parse parser "c")))

  (test-case "binding a literal and a wildcard"
    (define parser
      (peg (start s)
           (grammar (s (((bind prefix "a") (bind suffix _))
                        (list prefix suffix))))))
    (check-equal? (parse parser "ab") '("a" #\b)))

  (test-case "a predicate can reject a matched value"
    (define parser
      (peg (start s)
           (grammar
             (s (((bind x choice) (predicate (eq? x 'a))) x))
             (choice (("a") 'a)
                     (("b") 'b)))))
    (check-equal? (parse parser "a") 'a)
    (check-false (parse parser "b")))

  (test-case "zero or more repetitions"
    (define parser
      (peg (start s)
           (grammar (s (((bind xs (* "a")) eof) xs)))))
    (check-equal? (parse parser "aaa") '("a" "a" "a"))
    (check-equal? (parse parser "") '())
    (check-false (parse parser "aab")))

  (test-case "a nonterminal with a character parameter"
    (define parser
      (peg (start s)
           (grammar
             (s ((z) $))
             (z (((apply match-char #\a)) $))
             ((match-char expected)
              (((bind c _) (predicate (and (char? c) (char=? c expected)))) 1)))))
    (check-equal? (parse parser "a") 1)
    (check-false (parse parser "b")))

  (test-case "large input with overlapping alternatives"
    (define parser
      (peg (start s)
           (grammar
             (s (((bind xs (* letter)) eof) xs))
             (word (("alphabet") 'word))
             (letter ((word "!") 'word)
                     (("a") 'a)
                     (("b") 'b)))))
    (define input (build-string 100000 (lambda (i) (if (even? i) #\a #\b))))
    (define expected (build-list (string-length input) (lambda (i) (if (even? i) 'a 'b))))
    (check-equal? (parse parser (open-input-string input)) expected)
    (check-equal? (parse parser "alphabet!ab") '(word a b)))

  (test-case "except excludes a pattern"
    (define parser
      (peg (start s)
           (grammar (s (((except "f")) $)))))
    (check-equal? (parse parser "a") #\a)
    (check-false (parse parser "f")))

  (test-case "a nonterminal can be passed as a parameter"
    (define parser
      (peg (start a)
           (grammar
             (a (((apply b) (apply c d)) $))
             (b (("b") $))
             ((c nt) ((nt "c") $))
             (d (("d") $)))))
    (check-equal? (parse parser "bdc") "c")
    (check-false (parse parser "bcc"))))
