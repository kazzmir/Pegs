#lang racket/base

;; A simple infix calculator made out of a peg
;; Try some of these inputs
;;
;; 1
;; 1 + 1
;; 5 * 90 - 32 / 2
;; cos(max(9+4,8 - 2)) - pi
;; 
;; Hit enter on a blank line to end input

(require racket/math
         racket/string
         "../peg.rkt")

(define calc
  (peg
    (start line)
    (grammar
      (line ((w (bind result expr) w eof) result))
      (w (((* space-tab)) (void)))
      (space-tab ((" ") $)
		 (("	") $))
      (expr ((prec1) $))
      (num (((bind digits (+ digit)) (bind decimal (? fraction)))
            (string->number (string-append "#e"
                                           (apply string-append digits)
                                           (if (null? decimal) "" decimal)))))
      (fraction (("." (bind digits (+ digit)))
                 (apply string-append "." digits)))
      (base (("(" w (bind e expr) w ")") e)
	    (((bind o op) w "(" w (bind e expr) w ")")
	      (o e))
	    (((bind o multi-op) w "(" w (bind e1 expr) (bind es (* w "," w expr)) w ")")
	     (apply o e1 es))
	    (("pi") pi)
	    ((num) $))
      (multi-op (("gcd") gcd)
		(("lcm") lcm)
		(("max") max)
		(("min") min))
      (op (("sinh") sinh) 
	  (("cosh") cosh)
	  (("random") random)
	  (("round") round)
	  (("floor") floor)
	  (("ceiling") ceiling)
	  (("truncate") truncate)
	  (("sin") sin)
	  (("cos") cos)
	  (("log") log))
      (digit (("0") $)
	     (("1") $)
	     (("2") $)
	     (("3") $)
	     (("4") $)
	     (("5") $)
	     (("6") $)
	     (("7") $)
	     (("8") $)
	     (("9") $))
      (prec-last ((base) $))
      (prec1 (((bind n prec2) w "+" w (bind e prec1))
	     (+ n e))
	    (((bind n prec2) w "-" w (bind e prec1))
	     (- n e))
	    ((prec2) $))
      (prec2 (((bind n prec3) w "*" w (bind e prec2))
	       (* n e))
	      (((bind n prec3) w "/" w (bind e prec2))
	       (/ n e))
	      ((prec3) $))
      (prec3 (((bind n prec4) w "^" w (bind e prec3))
	      (expt n e))
	     ((prec4) $))
      (prec4 (("-" (bind n expr)) (- n))
	     ((prec-last) $)))))

(module+ main
  (displayln "Type an arithmetic expression, or enter a blank line to quit.")
  (let loop ()
    (define line (read-line))
    (unless (or (eof-object? line) (string=? (string-trim line) ""))
      (define result (parse calc line))
      (if result
          (printf "= ~a\n" result)
          (displayln "Invalid expression"))
      (loop))))

(module+ test
  (require rackunit)
  (check-equal? (parse calc " 1 + 1 ") 2)
  (check-equal? (parse calc "5 * 90 - 32 / 2") 434)
  (check-equal? (parse calc "(2 + 3) * 4") 20)
  (check-equal? (parse calc "max(9+4,8 - 2)") 13)
  (check-= (parse calc "cos(max(9+4,8 - 2)) - pi") (- (cos 13) pi) 1e-12)
  (check-equal? (parse calc "1.02 + 0.1") 28/25)
  (check-false (parse calc "1 +"))
  (check-false (parse calc "1 junk")))
