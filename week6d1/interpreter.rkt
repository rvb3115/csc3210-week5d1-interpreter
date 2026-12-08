#lang racket
(require "util.rkt")

;homework week5 day 1, 9/22
;create a function, that "process" the parser's results
;if it is a var-exp, resolve the value if can find, otherwise output void error
;no other expression are supported, so all will prompt errors
(define
    process
    (lambda (parsed-exp [active-env environment]) (
        ;var-exp symbol
        cond
            ((null? parsed-exp) (displayln "ERROR: EMPTY PROGRAM."))
            ;error handler from the parser
            ((void? parsed-exp) (void))
            ;if it is a variable, we will resoleve the value, and return the resolved value
            ;programmer should be responsible for what he wrote, rather than hand it to the error handler
            ;since the parser already validate the statement of the language, interpreter can omit this stage, but it is still risky if you do not use the parser before interpreter
            ((equal? 'var-exp (car parsed-exp)) (resolve_env active-env (cadr parsed-exp)))
            ((equal? 'num-exp (car parsed-exp)) (car (cdr parsed-exp)))
            ((eq? 'math-exp (car parsed-exp))
             ;; AI-assisted: Evaluate each operand once in the current scope.
             (define left (process (caddr parsed-exp) active-env))
             (define right (process (cadddr parsed-exp) active-env))
             (if (and (number? left) (number? right))
                 (do_math (cadr parsed-exp) left right)
                 (displayln "INTERPRETER ERROR: non-numeric cannot apply math.")))
            ((eq? 'func-exp (car parsed-exp))
             ;; Each parsed binding is ((var-exp name) argument-expression).
             ;; Evaluate arguments in the caller before installing any parameter.
             (define call-scope
               (for/list ([binding (in-list (reverse (cadr parsed-exp)))])
                 (list (cadar binding) (process (cadr binding) active-env))))
             ;; Put the new frame first, so parameters shadow caller variables.
             (define call-env (cons call-scope active-env))
             ;; A for/fold acts like begin: run each statement in order and
             ;; keep the last value. Returning discards the local call-env;
             ;; the caller's environment was never mutated.
             (for/fold ([result (void)])
                       ([statement (in-list (cdr (caddr parsed-exp)))])
               (process statement call-env)))
            (else (displayln "ERROR: expression has not been supported yet."))
    ))
)

(provide (all-defined-out))
