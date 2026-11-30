#lang racket
(require "util.rkt")
;parser will translate my programming language into an intemediate form
;it will be reletively easier to execute

(define parse
  (lambda
      (exp)
    (cond
      ((memq exp '(True False)) (list 'bool-exp (list 'bool (eq? exp 'True))))
      ((symbol? exp) (list 'var-exp exp))
      ((number? exp) (list 'num-exp (list 'num exp)))
      ((string? exp) (list 'string-exp (list 'str exp)))
      ((null? exp) (error 'parse "empty statement"))
      ((equal? (car exp) 'main)
        (cons 'list-exp (map parse (cdr exp)))
      )
      ((and (equal? (length exp) 3) (equal? (cadr exp) '=))
        (list 'assign-exp
          (list
            (list 'var-exp (car exp))
            (parse (caddr exp))
          )
        )
      )
      ;a math is a triple element list, and the second element is a valid operator
      ;1 + a
      ((and (equal? (length exp) 3) (is_valid_math_op (cadr exp)))
        (list
          'math-exp
          (cadr exp)
          (parse (car exp))
          (parse (caddr exp))
        ))  ;math-exp has no error message here
      ;boolean expression: True/False; A OP B; !A
      ;Boolean literals above use bool-exp; operators use OP, A, B.
      ;The void below is AST metadata for a missing second operand, not a language value.
      ;when it is three elements, OP will be the operator, A and B will be the value
      ;when it is two elements, OP will be NOT, A will be the value, and B will be empty
      ((and (eq? (length exp) 3) (is_valid_boolean_op (cadr exp)))
       (list 'boolean-exp (cadr exp) (parse (car exp)) (parse (caddr exp))))
      ((and (eq? (length exp) 2) (eq? '! (car exp)))
       (list 'boolean-exp (car exp) (parse (cadr exp)) (void)))
      ;function expression
      ((equal? 'function (car exp))
        (if (and (equal? (length (cadr exp)) (length (cadddr exp))) (not (null? (caddr exp))))
          (list
            'func-exp
            (create_pair_list '() (map parse (cadr exp)) (map parse (cadddr exp)))
            (cons 'list-exp (map parse (caddr exp)))
          )
          (error 'parse "invalid anonymous function definition"))
      )
      ;ask (boolean) true false
      (
        (equal? 'ask (car exp))
        (list
          'ask-exp
          (parse (cadr exp))
          (cons 'list-exp (map parse (caddr exp)))
          (cons 'list-exp (map parse (cadddr exp)))
        )
      )
      ;while (boolean S) (S1, S2, S3, ...)
      ((equal? 'while (car exp))
        (list
          'while-exp
          (parse (cadr exp))
          (cons
            'list-exp
            (map parse (caddr exp))
          )
        )
      )
      ;(do-while (S1, S2, S3, ...) (boolean S))
      ((equal? 'do-while (car exp))
        (list
          'do-while-exp
          (cons
            'list-exp
            (map parse (cadr exp))
          )
          (parse (caddr exp))
        )
      )
      ;(for (list-exp S0_1, S0_2, ...) (boolean S) (list-exp S1_1, S1_2, ...) (list-exp S2_1, S2_2, ...))
      ((equal? 'for (car exp))
        (list
          'for-exp
          (cons
            'list-exp
            (map parse (cadr exp))
          )
          (parse (caddr exp))
          (cons
            'list-exp
            (map parse (cadddr exp))
          )
          (cons
            'list-exp
            (map parse (cadr (cdddr exp)))
          )
        )
      )
      ((equal? 'fire (car exp)) (list 'fire-exp (parse (cadr exp))))
  ;(func add (a b) (
  ;  (c = a + b)
  ;  (return c)
  ;))
      ((equal? 'func (car exp))
        (list
          'assign-exp
          (list
            (parse (cadr exp))
          ;do we store the parsed function definition in the variable scope or do we store the non-parsed form
            (list
              'new-func-exp
              (map parse (caddr exp))
              (cons
                'list-exp
                (map parse (cadddr exp))
              )
            )
          )
        )
      )
      ((equal? 'return (car exp))
        (list
          'return-exp
          (parse (cadr exp))
        )
      )
      ((equal? 'call (car exp))
        (list
          'call-exp
          (parse (cadr exp))
          (map parse (caddr exp))
        )
      )
      (else (error 'parse "unsupported statement: ~e" exp))
    )
  )
)

(provide (all-defined-out))
