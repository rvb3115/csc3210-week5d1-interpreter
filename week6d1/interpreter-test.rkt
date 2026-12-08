#lang racket
(require rackunit "parser.rkt" "interpreter.rkt")

(define (eval exp) (process (parse exp)))

(test-case "class example"
  (check-equal? (eval '(function (a b) ((a * b)) (4 5))) 20))
(test-case "argument evaluation uses the caller's scope"
  (check-equal? (eval '(function (a b) ((a - b)) (b a))) 1))
(test-case "the last body statement provides the result"
  (check-equal? (eval '(function (a b) ((a + b) (a * b)) (6 7))) 42))
(test-case "body statements execute in sequence"
  (check-exn exn:fail:contract:divide-by-zero?
             (lambda () (eval '(function (x) ((x / 0) (x + 3)) (2))))))
(test-case "nested scopes can see outer parameters"
  (check-equal? (eval '(function (a) ((function (b) ((a + b)) (5))) (10))) 15))
(test-case "nested shadowing does not change the caller"
  (check-equal? (eval '(function (a) (((function (a) ((a * 2)) (4)) + a)) (10))) 18)
  (check-equal? (eval 'a) 1))
(test-case "local names do not leak"
  (check-equal? (eval '(function (q) (q) (7))) 7)
  (check-true (void? (eval 'q))))
(test-case "a zero-argument call has a valid empty frame"
  (check-equal? (eval '(function () ((a + b)) ())) 3))
(test-case "nested argument expressions work"
  (check-equal? (eval '(function (q) ((q + 2)) (((a + b) * 3)))) 11))
