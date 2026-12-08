#lang racket
(require "parser.rkt" "interpreter.rkt")

(define (demo label expr)
  (printf "~a\n  ~s\n  => ~s\n\n" label expr (process (parse expr))))

(demo "Class example" '(function (a b) ((a * b)) (4 5)))
(demo "Multiple body statements (last value)" '(function (a b) ((a + b) (a * b)) (6 7)))
(demo "Nested call with outer parameter" '(function (a) ((function (b) ((a + b)) (5))) (10)))
(demo "Caller variable a after the calls" 'a)
