#lang racket
(require rackunit rackunit/text-ui racket/runtime-path
         "parser.rkt" "util.rkt" "interpreter.rkt")
(define-runtime-path main-file "main.rkt")
(define (run exp) (process (parse exp)))
(define (fresh!) (update_base_environment (list scope)))
(define (all-tagged? env)
  (andmap (lambda (frame)
            (andmap (lambda (binding)
                      (and (= (length binding) 2)
                           (symbol? (car binding))
                           (tagged-value? (cadr binding)))) frame)) env))
(define (output-of exp)
  (with-output-to-string (lambda () (void (run exp)))))
(define expected-heap-output (string-join
  '("#1"
    "#2"
    "#3"
    "(num 3)"
    "(str abc)"
    "(bool #t)"
    "(num 10)"
    "(str xyz)"
    "(bool #t)"
    "((#3 (bool #t)) (#2 #empty) (#1 (num 10)))"
    "#4"
    "((#4 (num 7)) (#3 (bool #t)) (#2 #empty) (#1 (num 10)))"
    "Heap error: #2 has been deleted"
    "Heap error: #99 does not exist"
    "Heap error: #2 has been deleted") "\n"))
(define suite
  (test-suite
   "Week 11 tagged values"
   (test-case "Sections 1-7: exact output; section 8: complete tagged environment"
     (fresh!)
     (define output (with-output-to-string (lambda () (dynamic-require main-file #f))))
     (define port (open-input-string output))
     (check-equal? (for/list ([i (in-range 24)]) (read-line port))
                   '("1" "hello" "True" "3" "6" "5" "True" "True" "False"
                     "abc" "True" "False" "right" "3" "1" "7" "True" "void"
                     "6" "1" "25" "6" "1" "25"))
     ; display omits quotes on strings, so compare the displayed datum and EOF.
     (check-equal? (read port) (read (open-input-string (format "~a" environment))))
     ; main continues into the heap tests after this first environment datum.
     (check-equal? (string-trim (port->string port)) expected-heap-output)
     (check-true (all-tagged? environment))
     (check-equal? (length environment) 1)
     (for ([name '(n g s running more)]
           [value '((num 6) (bool #t) (str "abc") (bool #f) (bool #f))])
       (check-equal? (resolve_env environment name) value))
     (for ([name '(add is_big nothing gcd_loop gcd_rec)])
       (check-equal? (car (resolve_env environment name)) 'func))
     ; Independent host oracle, including zero in either argument.
     (for* ([x '(0 1 2 5 17 18 48 75 100)]
            [y '(0 1 2 5 17 18 48 75 100)]
            [function '(gcd_loop gcd_rec)])
       (check-equal? (run `(call ,function (,x ,y))) (list 'num (gcd x y)))))
   (test-case "Literal tags and strings named True or False"
     (fresh!)
     (for ([literal '(1 "hello" True False "True" "False")]
           [value '((num 1) (str "hello") (bool #t) (bool #f) (str "True") (str "False"))])
       (check-equal? (run literal) value)))
   (test-case "All arithmetic operations preserve tags and support nesting"
     (fresh!)
     (for ([exp '((7 + 3) (7 - 3) (7 * 3) (7 / 2) (7 // 2) (7 % 3) ((2 + 3) * 4))]
           [result '(10 4 21 7/2 3 1 20)])
       (check-equal? (run exp) (list 'num result)))
     (check-exn #rx"expect num" (lambda () (run '(True + 1)))))
   (test-case "Comparisons, logical operators, and checked negation"
     (fresh!)
     (for ([exp '((2 > 1) (2 >= 2) (1 < 2) (2 <= 2) (True && False) (True || False) (! False))]
           [result '(#t #t #t #t #f #t #t)])
       (check-equal? (run exp) (list 'bool result)))
     (for ([exp '((! 1) (False && 1) (True || 1))])
       (check-exn #rx"expect bool" (lambda () (run exp)))))
   (test-case "Equality uses string content and handles type mismatches deliberately"
     (fresh!)
     (check-equal? (run `(,(string-copy "abc") == ,(string-copy "abc"))) '(bool #t))
     (check-equal? (run '("abc" == "xyz")) '(bool #f))
     (check-equal? (run '(True == False)) '(bool #f))
     (check-equal? (run '(1 === "1")) '(bool #f))
     (check-equal? (run '(1 === 1)) '(bool #t))
     (check-exn #rx"expect num" (lambda () (run '(1 == "1")))))
   (test-case "Every condition rejects a non-Boolean and restores its scope"
     (for ([exp '((ask 0 () ()) (while 0 ()) (do-while () 0) (for () 0 () ()))])
       (fresh!)
       (check-exn #rx"expect bool" (lambda () (run exp)))
       (check-equal? environment (list scope))))
   (test-case "False conditions, do-while once, and for body/step order"
     (fresh!)
     (check-equal? (output-of '(main
                                (ask False ((fire "wrong")) ((fire "right")))
                                (while False ((fire "wrong")))
                                (do-while ((fire "once")) False)
                                (for () False () ((fire "wrong")))
                                (total = 0)
                                (for ((i = 0)) (i < 4) ((i = (i + 1)))
                                     ((total = (total + i))))
                                (fire total))) "right\nonce\n6\n")
     (check-true (void? (resolve_env environment 'i)))
     (check-true (all-tagged? environment)))
   (test-case "Named and anonymous parameters retain their tags"
     (fresh!)
     (check-equal? (run '(function (x y) ((return (x + y))) (3 4))) '(num 7))
     (void (run '(main (func identity (x) ((return x))) (func empty () ()))))
     (for ([arg '(8 "abc" True False)]
           [value '((num 8) (str "abc") (bool #t) (bool #f))])
       (check-equal? (run `(call identity (,arg))) value))
     (check-equal? (run '(call empty ())) tagged-void)
     (check-exn #rx"argument count" (lambda () (run '(call identity ())))))
   (test-case "Nested calls, source-order arguments, and local shadowing"
     (fresh!)
     (void (run '(main
                  (count = 0)
                  (func next () ((count = (count + 1)) (return count)))
                  (func digits (a b) ((return ((a * 10) + b))))
                  (func nested () ((return (call digits ((call next ()) (call next ())))))))))
     (check-equal? (run '(call nested ())) '(num 12))
     (check-equal? (run 'a) '(num 1))
     (check-equal? (run 'b) '(num 2))
     (check-equal? (length environment) 1))
   (test-case "Early return escapes every loop and skips subsequent statements"
     (for ([body '(((while True ((return 9))) (fire "wrong"))
                   ((do-while ((return 9)) True) (fire "wrong"))
                   ((for () True ((fire "wrong")) ((return 9))) (fire "wrong")))])
       (fresh!)
       (void (run `(func early () ,body)))
       (check-equal? (output-of '(fire (call early ()))) "9\n")
       (check-equal? (length environment) 1)))
   (test-case "Explicit return of void still stops execution"
     (fresh!)
     (void (run '(main (func empty () ())
                       (func outer () ((return (call empty ())) (fire "wrong"))))))
     (check-equal? (output-of '(fire (call outer ()))) "void\n"))
   (test-case "Function errors restore scopes; return outside functions is rejected"
     (fresh!)
     (void (run '(func bad (x) ((return (x + True))))))
     (define before environment)
     (check-exn #rx"expect num" (lambda () (run '(call bad (1)))))
     (check-equal? environment before)
     (check-exn #rx"outside a function" (lambda () (run '(return 1)))))
   (test-case "Statements, missing variables, and legacy blocks return tagged values"
     (fresh!)
     (for ([exp '((main) (x = 1) (ask False () ()) (while False ())
                         (do-while () False) (for () False () ()) unknown)])
       (check-equal? (run exp) tagged-void))
     (check-equal? (with-output-to-string (lambda () (check-equal? (run '(fire 1)) tagged-void))) "1\n")
     (check-equal? (process '(bulk-exp)) tagged-void)
     (check-equal? (process '(bulk-exp (num-exp (num 4)))) '(num 4)))
   (test-case "Active function frames and return slots are fully tagged"
     (fresh!)
     (void (run '(func inspect (x) ())))
     ; Observe live parameter and return storage directly, not only final globals.
     (with_scope (list (list '|#return| no-return) (list 'x '(str "abc")))
       (lambda ()
         (check-true (all-tagged? environment))
         (check-false (has_returned))
         (check-equal? (run '(return x)) '(str "abc"))
         (check-true (has_returned))
         (check-true (all-tagged? environment)))))
   (test-case "Storage helpers reject untagged values; empty environment insert works"
     (fresh!)
     (check-exn #rx"tagged value" (lambda () (wolf_env environment 'bad 1)))
     (check-exn #rx"tagged value" (lambda () (update_scope scope 'bad #f)))
     (update_base_environment '())
     (wolf_env environment 'x '(num 1))
     (check-equal? environment '(((x (num 1))))))
   (test-case "Parser safely recognizes empty main and rejects invalid statements"
     (fresh!)
     (check-equal? (parse '(main)) '(list-exp))
     (check-exn exn:fail? (lambda () (parse '())))
     (check-exn exn:fail? (lambda () (parse '(unsupported)))))))
(module+ test
  (define failures (run-tests suite))
  (unless (zero? failures) (error 'tests "~a test cases failed" failures)))
