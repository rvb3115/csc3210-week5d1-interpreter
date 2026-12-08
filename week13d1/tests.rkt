#lang racket
(require rackunit "parser.rkt" "interpreter.rkt" "heap.rkt" "util.rkt" "math-program.rkt")
(define (go exp) (process (parse exp)))
(define (number exp) (cadr (go exp)))
(define (cached n [owner 'math]) (number `(call (,owner --> cached) (,n))))
(define (count-cache) (number '(math -> cache-work)))
(define (setup!)
  (update_base_environment (list scope))
  (go math-program)
  (go '(main
         (cls Box (contents child)
           ((func set-value (v) (((this -> contents) = v)))
            (func get-value () ((return (this -> contents))))
            (func child-value () ((return (call ((this -> child) --> get-value) ()))))
            (func bump () ((call (this --> set-value) (((this -> contents) + 1)))))
            (func bad () ((while True ((fire (this -> missing))))))))
         (left = (new Box (7 None)))
         (right = (new Box 9 left))
         (alias-box = left))))
(module+ test
  (setup!)
  (test-case "constructor installs initial values and returns a heap reference"
    (check-equal? (car (go 'left)) 'object)
    (check-equal? (go '(left -> contents)) '(num 7)))
  (test-case "None and nested receiver reference"
    (check-equal? (go '(left -> child)) '(empty |#empty|))
    (check-equal? (go '(call (right --> child-value) ())) '(num 7)))
  (test-case "write outside, write inside through this, alias and another method call"
    (go '((alias-box -> contents) = 14))
    (check-equal? (number '(left -> contents)) 14)
    (go '(call (left --> bump) ()))
    (check-equal? (number '(call (right --> child-value) ())) 15)
    (check-equal? (number '(alias-box -> contents)) 15))
  (test-case "same class objects have independent fields"
    (check-equal? (number '(right -> contents)) 9))
  (test-case "unknown property read and write both fail"
    (check-exn #rx"Unknown property: phantom" (lambda () (go '(left -> phantom))))
    (check-exn #rx"Unknown property: phantom" (lambda () (go '((left -> phantom) = 1)))))
  (test-case "unknown methods fail and bad nested scopes unwind"
    (check-exn #rx"Unknown method: phantom on Box" (lambda () (go '(call (left --> phantom) ()))))
    (check-exn #rx"Unknown property: missing" (lambda () (go '(call (left --> bad) ()))))
    (check-equal? (length environment) 1)
    (check-equal? (number '(call (left --> get-value) ())) 15))
  (test-case "constructor rejects both low and high arity"
    (check-exn #rx"expected 2, got 1" (lambda () (go '(new Box 1))))
    (check-exn #rx"expected 2, got 3" (lambda () (go '(new Box 1 None 3)))))
  (test-case "recursive calls and exact slow call counts"
    (for ([n '(10 15 20)] [v '(55 610 6765)] [c '(177 1973 21891)])
      (go '((math -> slow-work) = 0))
      (check-equal? (number `(call (math --> slow) (,n))) v)
      (check-equal? (number '(math -> slow-work)) c)))
  (test-case "cache entries persist, and cache hits do no new work"
    (check-equal? (cached 10) 55) (check-equal? (count-cache) 11)
    (check-equal? (cached 10) 55) (check-equal? (cached 5) 5) (check-equal? (count-cache) 11)
    (check-equal? (cached 30) 832040) (check-equal? (count-cache) 31)
    (check-equal? (cached 50) 12586269025) (check-equal? (count-cache) 51))
  (test-case "same Math object shares cache across variables; a fresh Math doesn't"
    (go '(alias = math))
    (check-equal? (cached 50 'alias) 12586269025) (check-equal? (count-cache) 51)
    (check-equal? (cached 51 'alias) 20365011074) (check-equal? (count-cache) 52)
    (check-equal? (cached 51) 20365011074) (check-equal? (count-cache) 52)
    (go '(new-math = (new Math None 0 0)))
    (check-equal? (number '(new-math -> cache-work)) 0))
  (test-case "ordinary functions and existing loop syntax still run"
    (go '(main (func add (x y) ((return (x + y))))
                (s = 0)
                (for ((i = 0)) (i < 3) ((i = (i + 1))) ((s = (s + i))))))
    (check-equal? (number '(call add (7 5))) 12)
    (check-equal? (number 's) 3)))
