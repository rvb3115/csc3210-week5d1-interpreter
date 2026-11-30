#lang racket

(define
  scope
  (list ;key-value pairs
   (list 'a (list 'num 1)) ;(#symbol value)
   (list 'b (list 'num 2))
   (list 'c (list 'str "ccc"))
   (list 'e (list 'bool #t))
   (list 'f (list 'bool #f))
   )
  )

;data types
;#data-type
;#number?: num
;#symbol?: sym
;#boolean?: bool
;#string?: str
;#function?: func
;#class?: cls: it holds the definition of the class
;#object?: obj
;#void?: |void

;var_env:= var_scop x (var_env)
(define
  environment
  (list scope)
  )

;define a function that can pass in a variable name, and resolve it
;(resolve #symbol) -> value or null
(define
  resolve
  (lambda (var_scope var_name)
    (cond
     ((null? var_scope) (void))
     ((eq? (car (car var_scope)) var_name) (cadr (car var_scope)))
     (else (resolve (cdr var_scope) var_name))
     )
    )
  )

;expand that the resolve will work in the environment. it check the first scope, until the root
(define
  resolve_env
  (lambda (var_env var_name)
    (cond
      ((null? var_env) (void))
      ((void? (resolve (car var_env) var_name)) (resolve_env (cdr var_env) var_name))
      (else (resolve (car var_env) var_name))
      )
    )
  )

;define a function that can store new variable name and value
;when variable name already in memory, then
(define
  dog
  (lambda (var_scope var_name var_value)
    (require-tagged var_value)
    (cond
      ((null? var_scope) (set! scope (cons (list var_name var_value) var_scope)))
      ((void? (resolve var_scope var_name)) (set! scope (cons (list var_name var_value) var_scope)))
      (else (displayln "### ERROR ### Variable name has been used."))
      )
    )
  )
; Replace an existing entry in an association list without changing its position.
; Variable scope writers validate tags before calling this generic helper.
(define
  update_pair
  (lambda (left_part lst key value)
    (cond
      ((null? lst) left_part)
      ((eq? (car (car lst)) key) (append left_part (list (list key value)) (cdr lst)))
      (else (update_pair (append left_part (list (car lst))) (cdr lst) key value))
      )
    )
  )

;insert and update
(define
  wolf
  (lambda (var_scope var_name var_value)
    (require-tagged var_value)
    (cond
      ((null? var_scope) (dog var_scope var_name var_value))
      ((void? (resolve var_scope var_name)) (dog var_scope var_name var_value))
      (else (set! scope (update_pair '() var_scope var_name var_value)))
      )
    )
  )

;this is the version return the updated scope that doing the scope insert_or_update
(define
  update_scope
  (lambda (var_scope var_name var_value)
    (require-tagged var_value)
    (cond
      ((null? var_scope) (list (list var_name var_value)))
      ((void? (resolve var_scope var_name)) (cons (list var_name var_value) var_scope))
      (else (update_pair '() var_scope var_name var_value))
      )
    )
  )

;expland the wolf(insert or update) to the variable environment
;we need to confirm there is no scope contains the variable name, then we will insert into the top scope of the environment (as a stack)
;otherwise, we will try to check which scope has the variable name, and update it.
(define
  wolf_env
  (lambda (var_env var_name var_value)
    (require-tagged var_value)
    (cond
      ;when variable has not been take, insert into the top scope
      ((void? (resolve_env var_env var_name))
       ;wolf is updating the global variable scope
       (if
        (null? var_env)
        (set! environment (list (list (list var_name var_value))))
        (set! environment (append (list (cons (list var_name var_value) (car var_env))) (cdr var_env)))
        ))
      (else
       (letrec
           ((update_env (lambda (left right)
                          (cond
                            ;if the right is empty, return left
                            ((null? right) left)
                            ;if the first scope of the right has the variable, update it, and move it to the left, and return the left + right
                            ((not (void? (resolve (car right) var_name)))
                             (append
                              left
                             (list (update_scope (car right) var_name var_value))
                             (cdr right)))
                            (else
                             (update_env (append left (list (car right))) (cdr right)))
                            )
                          )
                        )
            )
         (set! environment (update_env '() var_env))
         )
       )
      )
    )
  )

(define
  is_valid_math_op
    (lambda
      (op)
        (cond
          ((equal? '+ op) #t)
          ((equal? '- op) #t)
          ((equal? '* op) #t)
          ((equal? '/ op) #t)
          ((equal? '// op) #t)
          ((equal? '% op) #t)
          (else #f)
        )
    )
)

(define
  is_valid_boolean_op
    (lambda
      (op)
        (cond
          ((eq? op '>) #t)
          ((eq? op '>=) #t)
          ((eq? op '<) #t)
          ((eq? op '<=) #t)
          ((eq? op '==) #t)
          ((eq? op '===) #t)
          ((eq? op '&&) #t)
          ((eq? op '||) #t)
          (else #f)
        )
    )
)

;create a function that can used to determine what math should use based on the symbol operator, and applies on
; the operand parsed into the function
(define (do_math op left_operand right_operand)
  (define left_val (check_type 'num left_operand))
  (define right_val (check_type 'num right_operand))
  (list 'num
        (case op
          [(+) (+ left_val right_val)]
          [(-) (- left_val right_val)]
          [(*) (* left_val right_val)]
          [(/) (/ left_val right_val)]
          [(//) (quotient left_val right_val)]
          [(%) (modulo left_val right_val)]
          [else (error 'do_math "unknown operator: ~a" op)])))

; Both equality forms compare payloads structurally (including strings).
; == requires matching types; === returns False when the types differ.
(define (calculate_boolean op left_operand right_operand)
  (list 'bool
        (case op
          [(>) (> (check_type 'num left_operand) (check_type 'num right_operand))]
          [(>=) (>= (check_type 'num left_operand) (check_type 'num right_operand))]
          [(<) (< (check_type 'num left_operand) (check_type 'num right_operand))]
          [(<=) (<= (check_type 'num left_operand) (check_type 'num right_operand))]
          [(==) (equal? (cadr left_operand)
                        (check_type (car left_operand) right_operand))]
          [(===) (equal? left_operand right_operand)]
          [(&& ||)
           ; Validate both operands even when Scheme could short-circuit.
           (define left_val (check_type 'bool left_operand))
           (define right_val (check_type 'bool right_operand))
           (if (eq? op '&&) (and left_val right_val) (or left_val right_val))]
          [else (error 'calculate_boolean "unknown operator: ~a" op)])))

(define (create_pair_list lst_ret lst1 lst2)
  (unless (= (length lst1) (length lst2))
    (error 'call "argument count does not match parameter count"))
  (append lst_ret (map list lst1 lst2)))

(define
  update_base_environment
  (lambda (new_env)
    (set! environment new_env)
  )
)

(define
  push_scope_to_environment
  (lambda (scope)
    (set! environment (cons scope environment))
  )
)

(define
  pop_scope_from_environment
  (lambda ()
    (set! environment (cdr environment))
  )
)

;by given (num 1), we need to check if this is the data type num we want
(define tagged-void '(void void))
; Internal return bookkeeping is tagged too. A returned void is distinct.
(define no-return '(sym |#none|))

(define (tagged-value? value)
  (and (list? value) (= (length value) 2)
       (case (car value)
         [(num) (number? (cadr value))]
         [(str) (string? (cadr value))]
         [(bool) (boolean? (cadr value))]
         [(sym) (symbol? (cadr value))]
         [(func) (and (list? (cadr value))
                      (= (length (cadr value)) 3)
                      (eq? (caadr value) 'new-func-exp))]
         [(void) (eq? (cadr value) 'void)]
         [else #f])))

(define (check_type type pair)
  (if (and (tagged-value? pair) (eq? type (car pair)))
      (cadr pair)
      (error 'check_type "Data type error: expect ~a; received ~e." type pair)))

(define (require-tagged value)
  (unless (tagged-value? value)
    (error 'scope "expected a tagged value; received ~e" value)))

(provide (all-defined-out))
