#lang racket
(require "parser.rkt" "interpreter.rkt")

(define (demo expr)
  (printf "~s => ~s\n" expr (process (parse expr))))

(demo '(a > b))
(demo '(a <= b))
(demo '((a < b) and (2 == b)))
(demo '(! (a == b)))
(demo '(ask (a < b) ((a + b) (6 * 7)) ((1 / 0))))
(demo '(ask (a > b) ((1 / 0)) ((a + b) (6 * 8))))
(demo '(function (x) ((ask (x >= 10) ((x + 1)) ((x - 1)))) (10)))
