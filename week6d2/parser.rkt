#lang racket
(require "util.rkt")

(define boolean-ops '(> == < >= <= and or))

;; AI-assisted: Parse a list of statements into the starter's bulk-exp shape.
(define (parse-bulk statements)
  (define parsed (map parse statements))
  (if (ormap void? parsed) (void) (cons 'bulk-exp parsed)))

(define (parse-error msg)
  (displayln (string-append "PARSER ERROR: " msg)))

(define (parse exp)
  (cond
    [(boolean? exp) (list 'bool-literal exp)]
    [(symbol? exp) (list 'var-exp exp)]
    [(number? exp) (list 'num-exp exp)]
    [(string? exp) (list 'string-exp exp)]
    [(not (and (list? exp) (pair? exp))) (parse-error "expected an expression.")]
    [(eq? (car exp) 'ask)
     ;; Validate the shape before taking fields, and keep the two blocks separate.
     (if (and (= (length exp) 4) (list? (caddr exp)) (list? (cadddr exp)))
         (let ([test (parse (cadr exp))]
               [yes (parse-bulk (caddr exp))]
               [no (parse-bulk (cadddr exp))])
           (if (ormap void? (list test yes no))
               (void)
               (list 'ask-exp test yes no)))
         (parse-error "expected (ask condition (true-statements ...) (false-statements ...))."))]
    [(eq? (car exp) 'function)
     (if (and (= (length exp) 4)
              (list? (cadr exp)) (andmap symbol? (cadr exp))
              (list? (caddr exp)) (pair? (caddr exp))
              (list? (cadddr exp))
              (= (length (cadr exp)) (length (cadddr exp))))
         (let ([args (map parse (cadddr exp))]
               [body (parse-bulk (caddr exp))])
           (if (or (void? body) (ormap void? args))
               (void)
               (list 'func-exp
                     (create_pair_list '() (map parse (cadr exp)) args)
                     body)))
         (parse-error "this is not a valid anonymous function definition."))]
    [(memq (car exp) '(! not))
     (if (= (length exp) 2)
         (let ([operand (parse (cadr exp))])
           (if (void? operand) (void) (list 'not-exp operand)))
         (parse-error "negation needs exactly one operand."))]
    [(and (= (length exp) 3)
          (or (is_valid_math_op (cadr exp)) (memq (cadr exp) boolean-ops)))
     (define tag (if (is_valid_math_op (cadr exp)) 'math-exp 'bool-exp))
     (define left (parse (car exp)))
     (define right (parse (caddr exp)))
     (if (or (void? left) (void? right))
         (void)
         (list tag (cadr exp) left right))]
    [else (parse-error "the statement has not been supported yet.")]))

(provide (all-defined-out))
