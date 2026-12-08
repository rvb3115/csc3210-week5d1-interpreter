#lang racket
(require "util.rkt")

(define (interpreter-error msg)
  (displayln (string-append "INTERPRETER ERROR: " msg)))

(define (process-boolean op left-exp right-exp)
  (define left (process left-exp))
  (case op
    [(and or)
     ;; AI-assisted: Evaluate the right operand only if it can affect the answer.
     ;; Racket treats numbers as truthy, so explicitly require boolean values.
     (cond
       [(not (boolean? left)) (interpreter-error "logical operands must be boolean.")]
       [(and (eq? op 'and) (not left)) #f]
       [(and (eq? op 'or) left) #t]
       [else
        (define right (process right-exp))
        (if (boolean? right) right
            (interpreter-error "logical operands must be boolean."))])]
    [else
     (define right (process right-exp))
     (cond
       [(or (void? left) (void? right))
        (interpreter-error "comparison operands must have values.")]
       [(eq? op '==)
        (if (and (number? left) (number? right)) (= left right) (equal? left right))]
       [(and (real? left) (real? right))
        (case op [(>) (> left right)] [(<) (< left right)]
          [(>=) (>= left right)] [(<=) (<= left right)]
          [else (interpreter-error "unknown boolean operator.")])]
       [else (interpreter-error "ordered comparisons need real numbers.")])]))

(define (process parsed-exp)
  (cond
    [(void? parsed-exp) (void)]
    [(not (pair? parsed-exp)) (interpreter-error "empty or invalid expression.")]
    [else
     (case (car parsed-exp)
       [(var-exp) (resolve_env environment (cadr parsed-exp))]
       [(num-exp string-exp bool-literal) (cadr parsed-exp)]
       [(math-exp)
        ;; Process each operand once; either operand can contain a call or ask.
        (define left (process (caddr parsed-exp)))
        (define right (process (cadddr parsed-exp)))
        (if (and (number? left) (number? right))
            (do_math (cadr parsed-exp) left right)
            (interpreter-error "math operands must be numeric."))]
       [(bool-exp) (process-boolean (cadr parsed-exp) (caddr parsed-exp) (cadddr parsed-exp))]
       [(not-exp)
        (define value (process (cadr parsed-exp)))
        (if (boolean? value) (not value)
            (interpreter-error "negation needs a boolean operand."))]
       [(ask-exp)
        ;; Only the chosen bulk-exp is executed. Extract its final value so
        ;; nested asks and function bodies can use it like any expression.
        (define test (process (cadr parsed-exp)))
        (if (boolean? test)
            (cadadr (process (if test (caddr parsed-exp) (cadddr parsed-exp))))
            (interpreter-error "ask requires a boolean condition."))]
       [(func-exp)
        (define caller-env environment)
        (define bindings
          (for/list ([pair (in-list (reverse (cadr parsed-exp)))])
            (list (cadar pair) (process (cadr pair)))))
        ;; Restore the caller's scope even if evaluating the selected branch raises.
        (dynamic-wind
         (lambda () (update_base_environment (cons bindings caller-env)))
         (lambda () (cadadr (process (caddr parsed-exp))))
         (lambda () (update_base_environment caller-env)))]
       [(bulk-exp)
        ;; Preserve the starter's terminator/bulk-ret contract, including empty blocks.
        (define result
          (for/fold ([last-value (void)]) ([statement (in-list (cdr parsed-exp))])
            (process statement)))
        (list 'terminator-exp (list 'bulk-ret result))]
       [else (interpreter-error "expression has not been supported yet.")])]))

(provide (all-defined-out))
