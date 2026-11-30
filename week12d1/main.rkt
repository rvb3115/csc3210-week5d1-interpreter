#lang racket
(require "parser.rkt")
(require "util.rkt")
(require "interpreter.rkt")
(require "heap.rkt")

;### homework: data type in the variable scope
;every value of our language is a tagged pair (type value), e.g. (num 1) (str "ccc") (bool #t)
;complete the data type update so that all the tests below run, and print the expected output in the comments
;starting scope: a = 1, b = 2, c = "ccc", e = True, f = False

;1. variables and literals
(void (process (parse '(
  main
  (fire a)        ;1
  (fire "hello")  ;hello
  (fire True)     ;True
))))

;2. math, and using a result again
(void (process (parse '(
  main
  (fire (a + b))          ;3
  (fire ((a + b) * 2))    ;6
  (n = ((a + b) * 2))
  (fire (n - 1))          ;5
))))

;3. comparison and logic
(void (process (parse '(
  main
  (fire (a < b))          ;True
  (g = (a < b))
  (fire (g && e))         ;True
  (fire (! e))            ;False
))))

;4. strings and equality
(void (process (parse '(
  main
  (s = "abc")
  (fire s)                ;abc
  (fire (s == "abc"))     ;True
  (fire (a === c))        ;False
))))

;5. conditions must be a boolean, and False must really be false
(void (process (parse '(
  main
  (ask f ((fire "wrong")) ((fire "right")))   ;right
  (running = True)
  (k = 0)
  (while running (
    (k = (k + 1))
    (ask (k == 3) ((running = False)) ())
  ))
  (fire k)                ;3
  (more = False)
  (m = 0)
  (do-while ((m = (m + 1))) more)
  (fire m)                ;1
))))

;6. functions
(void (process (parse '(
  main
  (func add (x y) (
    (z = (x + y))
    (return z)
  ))
  (fire (call add (3 4)))       ;7
  (func is_big (x) (
    (ask (x > 10) ((return True)) ((return False)))
  ))
  (fire (call is_big (20)))     ;True
  (func nothing () (
    (z = 1)
  ))
  (fire (call nothing ()))      ;void
))))

;7. gcd: recovered from this repository's week10d2/main.rkt.
; The former gcd_recursive is renamed gcd_rec, including its recursive call.
(void (process (parse '(main
  (func gcd_loop (x y)
    ((while (y > 0)
       ((r = (x % y)) (x = y) (y = r)))
     (return x)))
  (func gcd_rec (x y)
    ((ask (y == 0)
       ((return x))
       ((return (call gcd_rec (y (x % y))))))))
  (fire (call gcd_loop (48 18)))   ;6
  (fire (call gcd_loop (17 5)))    ;1
  (fire (call gcd_loop (100 75)))  ;25
  (fire (call gcd_rec (48 18)))    ;6
  (fire (call gcd_rec (17 5)))     ;1
  (fire (call gcd_rec (100 75)))   ;25
))))

;8. every value stored in the variable scope must be tagged, e.g. (n (num 6)) (g (bool #t)) (s (str abc))
(parameterize ([pretty-print-columns 90]) (pretty-display environment))

;### homework: heap
;the heap stores items as (id value), e.g. (|#1| (num 3)), and the newest item is at the front
;a deleted item stays in the heap as (id #empty), and its id is never used again
;complete heap.rkt so that the tests below print the expected output in the comments

;prints the error message instead of stopping the program
(define show_error
  (lambda (test)
    (with-handlers ((exn:fail? (lambda (e) (displayln (exn-message e))))) (test))))

;9. create-item: every new item gets a new id
(define p (create-item '(num 3)))
(define q (create-item '(str "abc")))
(define r (create-item '(bool #t)))
(displayln p)                   ;#1
(displayln q)                   ;#2
(displayln r)                   ;#3

;10. read-item: find the value by the id
(displayln (read-item p))       ;(num 3)
(displayln (read-item q))       ;(str abc)
(displayln (read-item r))       ;(bool #t)

;11. update-item: change one item, the others stay the same
(update-item p '(num 10))
(update-item q '(str "xyz"))
(displayln (read-item p))       ;(num 10)
(displayln (read-item q))       ;(str xyz)
(displayln (read-item r))       ;(bool #t)

;12. delete-item: the item becomes #empty, and its id is never used again
(delete-item q)
(displayln heap)                ;((#3 (bool #t)) (#2 #empty) (#1 (num 10)))
(define s (create-item '(num 7)))
(displayln s)                   ;#4
(displayln heap)                ;((#4 (num 7)) (#3 (bool #t)) (#2 #empty) (#1 (num 10)))

;13. errors: a deleted or unknown id cannot be used
(show_error (lambda () (read-item q)))             ;Heap error: #2 has been deleted
(show_error (lambda () (update-item '|#99| '(num 1))))   ;Heap error: #99 does not exist
(show_error (lambda () (delete-item q)))           ;Heap error: #2 has been deleted
