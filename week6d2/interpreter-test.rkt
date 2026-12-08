#lang racket
(require rackunit "parser.rkt" "interpreter.rkt")
(define (eval-source x) (process (parse x)))
(define (quiet f) (parameterize ([current-output-port (open-output-string)]) (f)))

(test-case "ask AST contains a condition and two bulk-exp nodes"
  (check-equal? (parse '(ask (a < b) (1) (2)))
                '(ask-exp (bool-exp < (var-exp a) (var-exp b))
                          (bulk-exp (num-exp 1)) (bulk-exp (num-exp 2)))))
(test-case "ordered comparisons return booleans"
  (check-eq? (eval-source '(a < b)) #t)
  (check-eq? (eval-source '(a > b)) #f)
  (check-eq? (eval-source '(a <= a)) #t)
  (check-eq? (eval-source '(b >= b)) #t))
(test-case "equality works for numbers, strings, and booleans"
  (check-eq? (eval-source '(2 == 2.0)) #t)
  (check-eq? (eval-source '("one" == "one")) #t)
  (check-eq? (eval-source '(#f == #t)) #f))
(test-case "boolean combinators and unary negation"
  (check-eq? (eval-source '((a < b) and (b == 2))) #t)
  (check-eq? (eval-source '((a > b) or (a == 1))) #t)
  (check-eq? (eval-source '(! (a == 1))) #f)
  (check-eq? (eval-source '(not #f)) #t))
(test-case "and and or skip an unnecessary operand"
  (check-eq? (eval-source '(#f and ((1 / 0) == 1))) #f)
  (check-eq? (eval-source '(#t or ((1 / 0) == 1))) #t))
(test-case "only the true block runs and its final statement wins"
  (check-equal? (eval-source '(ask (a < b) (3 42) ((1 / 0)))) 42))
(test-case "only the false block runs and its final statement wins"
  (check-equal? (eval-source '(ask (a > b) ((1 / 0)) (4 48))) 48))
(test-case "a taken empty block returns void"
  (check-true (void? (eval-source '(ask #t () (1))))))
(test-case "an ask composes with a function's local scope and math"
  (check-equal?
   (eval-source '(function (x) (((ask (x > 3) (x) (0)) + 1)) (10))) 11)
  (check-true (void? (eval-source 'x))))
(test-case "non-booleans and nonnumeric comparisons are rejected"
  (check-true (void? (quiet (lambda () (eval-source '(ask 0 (1) (2)))))))
  (check-true (void? (quiet (lambda () (eval-source '(#t and 4))))))
  (check-true (void? (quiet (lambda () (eval-source '("x" > 3)))))))
(test-case "malformed ask and not don't cause parser indexing errors"
  (check-true (void? (quiet (lambda () (parse '(ask #t (1)))))))
  (check-true (void? (quiet (lambda () (parse '(!)))))))
(test-case "error in a selected block restores the calling scope"
  (check-exn exn:fail:contract:divide-by-zero?
             (lambda () (eval-source '(function (a) ((ask #t ((1 / 0)) (0))) (10)))))
  (check-equal? (eval-source 'a) 1))
(test-case "starter bulk-exp wrapper remains compatible"
  (check-equal? (process '(bulk-exp (num-exp 3) (num-exp 5)))
                '(terminator-exp (bulk-ret 5))))
