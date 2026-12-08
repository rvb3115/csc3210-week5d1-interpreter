#lang racket
(require "util.rkt")
;parser will translate my programming language into an intemediate form
;it will be reletively easier to execute

(define parse
  (lambda
      (exp)
    (cond
      ;True and False are keywords, they must be checked before the variable
      ((or (eq? exp 'True) (eq? exp 'False))
        (list 'boolean-exp exp (void) (void)))
      ((eq? exp 'None) '(empty-exp))
      ((symbol? exp) (list 'var-exp exp))
      ((number? exp) (list 'num-exp (list 'num exp)))
      ((string? exp) (list 'string-exp (list 'str exp)))
      ((null? exp) (displayln "ERROR: empty statement"))
      ((equal? (car exp) 'main)
        (cons 'list-exp (map parse (cdr exp)))
      )
      ((and (equal? (length exp) 3) (equal? (cadr exp) '=))
        (list 'assign-exp
          (list
            (parse (car exp))
            (parse (caddr exp))
          )
        )
      )
      ((and (equal? (length exp) 3) (equal? (cadr exp) '->))
        (list 'property-exp
          (list
            (parse (car exp))
            (parse (caddr exp))
          )
        )
      )
      ((and (equal? (length exp) 3) (equal? (cadr exp) '-->))
        (list 'method-exp
          (list
            (parse (car exp))
            (parse (caddr exp))
          )
        )
      )
      ;a math is a triple element list, and the second element is a valid operator
      ;1 + a
      ((and (= (length exp) 3) (is_valid_math_op (cadr exp)))
        (list
          'math-exp
          (cadr exp)
          (parse (car exp))
          (parse (caddr exp))
        ))  ;math-exp has no error message here
      ;boolean expression: True/False (parsed at the top); A OP B; !A
      ;we unify everything into the same interface, OP, A, B
      ;when it is only true or false, OP will be TRUE OR FALSE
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
          (displayln "PARSER ERROR: this is not a valid anonymous function definition."))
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
      ;(cls class1 (property_list) (method_list)))
      ((equal? 'cls (car exp))
        (list
          'assign-exp
          (list
            (parse (cadr exp))
            (list
              'new-class-exp
              (map
                (lambda(item)
                  (parse item)
                )
                (caddr exp)
              )
              (map
                (lambda(item)
                  (let
                    ((parsed-item (parse item)))
                    (list
                      (parse (cadr item))
                      (cadr (cadr parsed-item))
                    )
                  )
                )
                (cadddr exp)
              )
            )
          )
        )
      )
      ; Keep the class name and parsed positional initializers separate.
      ((equal? 'new (car exp))
       (unless (and (>= (length exp) 2) (symbol? (cadr exp)))
         (error "Constructor syntax: (new Class value ...) or (new Class (values ...))"))
       (define args (cddr exp))
       ; A single list may be the argument list or one initializer expression.
       (define normalized
         (if (and (= (length args) 1) (list? (car args)))
             (let ([items (car args)])
               (if (or (and (pair? items) (memq (car items) '(new call)))
                       (and (= (length items) 3)
                            (or (memq (cadr items) '(-> -->)) (is_valid_math_op (cadr items))
                                (is_valid_boolean_op (cadr items))))
                       (and (= (length items) 2) (eq? (car items) '!)))
                   args items))
             args))
       (list 'constructor-exp (parse (cadr exp)) (map parse normalized)))
      (else (displayln "PARSER ERROR: the statement has not been supported yet."))
    )
  )
)

(provide (all-defined-out))