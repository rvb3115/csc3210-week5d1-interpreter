#lang racket
(require "util.rkt")
(require "heap.rkt")

;a return happened when the nearest #return slot is no longer #none
;outside of any function there is no slot, resolve_env gives void, so it never stops
(define
    has_returned
    (lambda ()
        (let ((ret (resolve_env environment '|#return|)))
            (not (or (void? ret) (eq? ret '|#none|))))
    )
)

 ; A method frame keeps its own receiver and return slot, including during recursion.
(define (with-scope bindings thunk)
  (dynamic-wind (lambda () (push_scope_to_environment bindings))
                thunk
                pop_scope_from_environment))

(define (run-frame bindings body)
  (with-scope (cons (list '|#return| '|#none|) bindings)
    (lambda ()
      (process body)
      (define ret (resolve_env environment '|#return|))
      (if (eq? ret '|#none|) (list 'void (void)) ret))))

(define (bound-method receiver name)
  (define class-data (object-class receiver))
  (define method (resolve (cadr (cadr class-data)) name))
  (when (void? method)
    (error (format "Unknown method: ~a on ~a" (cadr name) (car class-data))))
  (list 'bound-method (list receiver method)))

;homework week5 day 1, 9/22
;create a function, that "process" the parser's results
;if it is a var-exp, resolve the value if can find, otherwise output void error
;no other expression are supported, so all will prompt errors
(define
    process
    (lambda (parsed-exp)
    (
        ;var-exp symbol
        cond
            ((null? parsed-exp) (displayln "ERROR: EMPTY PROGRAM."))
            ;error handler from the parser
            ((void? parsed-exp) (void))
            ;if it is a variable, we will resoleve the value, and return the resolved value
            ;programmer should be responsible for what he wrote, rather than hand it to the error handler
            ;since the parser already validate the statement of the language, interpreter can omit this stage, but it is still risky if you do not use the parser before interpreter
            ;void means "not found" in resolve, every real value is tagged
            ((equal? 'var-exp (car parsed-exp))
                (let ((value (resolve_env environment (cadr parsed-exp))))
                    (if (void? value)
                        (error (format "ERROR: undefined variable ~a" (cadr parsed-exp)))
                        value
                    )
                )
            )
            ;the parser already tagged the literal: (num-exp (num 1)) -> (num 1)
            ((equal? 'num-exp (car parsed-exp)) (car (cdr parsed-exp)))
            ;(string-exp (str "abc")) -> (str "abc")
            ((equal? 'string-exp (car parsed-exp)) (car (cdr parsed-exp)))
            ((eq? 'empty-exp (car parsed-exp)) '(empty |#empty|))
            ((eq? 'property-exp (car parsed-exp))
             (object-field (process (caadr parsed-exp)) (cadadr parsed-exp)))
            ((eq? 'method-exp (car parsed-exp))
             (bound-method (process (caadr parsed-exp)) (cadadr parsed-exp)))
            ((eq? 'assign-exp (car parsed-exp))
             (define target (caadr parsed-exp))
             (define expr (cadadr parsed-exp))
             (case (car target)
               [(var-exp) (let ([value (process expr)])
                            (wolf_env environment (cadr target) value))]
               [(property-exp)
                (set-object-field! (process (caadr target)) (cadadr target) (process expr))]
               [else (error "Invalid assignment target")]))
            ((eq? 'math-exp (car parsed-exp))   ;math-exp + (math-exp + ...) (num-exp 10)
                (do_math
                    (cadr parsed-exp)
                    (process (caddr parsed-exp))
                    (process (cadddr parsed-exp))
                )
            )
            ((eq? 'boolean-exp (car parsed-exp))
                (cond
                    ;boolean True void void
                    ;(list 'bool #t) builds the value, ('bool #t) would call 'bool as a function
                    ((void? (caddr parsed-exp)) (if (eq? 'True (cadr parsed-exp)) (list 'bool #t) (list 'bool #f)))
                    ;boolean ! (var-exp a) void
                    ;process (var-exp a) -> (bool #t)
                    ((void? (cadddr parsed-exp)) (list 'bool (not (check_type 'bool (process (caddr parsed-exp))))))
                    ;boolean > (num-exp 1) (var-exp a)
                    (else (calculate_boolean (cadr parsed-exp) (process (caddr parsed-exp)) (process (cadddr parsed-exp))))
                )
            )
            ((eq? 'func-exp (car parsed-exp))
             (run-frame (for/list ([pair (in-list (reverse (cadr parsed-exp)))])
                          (list (cadar pair) (process (cadr pair))))
                        (caddr parsed-exp)))
            (
                (eq? 'ask-exp (car parsed-exp))
                    ;un-wrap the condition: (bool #f) is a list, which scheme counts as true
                    (if (check_type 'bool (process (cadr parsed-exp)))
                        (process (caddr parsed-exp))
                        (process (cadddr parsed-exp))
                )
            )
            ;create a scope, and add all the parameters and its value into the scope
            ;append the scope on top of the environment
            ;wrap the begin with each statement of the bulk-exp
            ;remove the scope when the execution completes
            ;done
            ;(bulk-exp
            ;  (math-exp + 1 2)
            ;  (var-exp a)
            ;)
            ;(bulk-exp)
            ;we will iterate every expressions in the list, and until it leaves no expression to execute
            ((eq? (car parsed-exp) 'bulk-exp)
                (
                    if (null? (cdr parsed-exp))
                        (list 'terminator-exp (list 'bulk-ret (void))) ;(bulk-exp)
                        (let
                            (
                                (ret_lst (map process (cdr parsed-exp)))
                            )
                            (list 'terminator-exp (list 'bulk-ret (list-ref ret_lst (- (length ret_lst) 1))))
                        )
                )
            )
            ((eq? (car parsed-exp) 'list-exp)
                ;walk through each statement, and check if it is return
                ;if it is a return, update the value of the varaible scope of the "#return" to be the value
                ;and it also stop the iterations of the execution
                ;if it is not a return, we simply run this expression, and make the iteration continues
                ;a return may also happen inside a nested ask/while, so check the #return slot after each statement
                (cond
                    ((null? (cdr parsed-exp)) (void))
                    (else
                        (begin
                            (process (cadr parsed-exp))
                            (if (has_returned)
                                (void)
                                (process (cons 'list-exp (cddr parsed-exp)))
                            )
                        )
                    )
                )
                ;(map process (cdr parsed-exp))
            )
            ((eq? (car parsed-exp) 'while-exp)
             (when (check_type 'bool (process (cadr parsed-exp)))
               (with-scope '() (lambda () (process (caddr parsed-exp))))
               (unless (has_returned) (process parsed-exp))))
            ((eq? (car parsed-exp) 'do-while-exp)
             (with-scope '() (lambda () (process (cadr parsed-exp))))
             (when (and (not (has_returned)) (check_type 'bool (process (caddr parsed-exp))))
               (process parsed-exp)))
            ((eq? (car parsed-exp) 'for-exp)
             (with-scope '()
               (lambda ()
                 (process (cadr parsed-exp))
                 (let loop ()
                   (when (and (not (has_returned)) (check_type 'bool (process (caddr parsed-exp))))
                     (with-scope '() (lambda () (process (cadr (cdddr parsed-exp)))))
                     (unless (has_returned)
                       (process (cadddr parsed-exp))
                       (loop)))))))
            ;store the value into the nearest #return slot, which belongs to the current function
            ((eq? (car parsed-exp) 'return-exp)
                (wolf_env environment '|#return| (process (cadr parsed-exp))))
            ;output is where the value leaves our language, so un-wrap it here
            ((eq? (car parsed-exp) 'fire-exp)
                (displayln (value_to_string (process (cadr parsed-exp)))))
            ;'new-func-exp
            ;(map parse (caddr exp))
            ;(list
                ; 'list-exp
                 ;(map parse (cadddr exp))
             ;)
            ;)
            ;a function is a value too: (func (new-func-exp params body))
            ((eq? (car parsed-exp) 'new-func-exp) (list 'func parsed-exp))
            ((eq? (car parsed-exp) 'call-exp)
             (define callable (process (cadr parsed-exp)))
             (define method? (eq? (car callable) 'bound-method))
             (define payload (if method? (cadr callable) #f))
             (define fn (if method? (cadr payload) (check_type 'func callable)))
             (define params (cadr fn))
             (define argv (caddr parsed-exp))
             (unless (= (length params) (length argv))
               (error (format "Wrong number of arguments: expected ~a, got ~a" (length params) (length argv))))
             ; Evaluate the arguments in the caller before binding this in the callee.
             (define bindings (map (lambda (p a) (list (cadr p) (process a))) params argv))
             (run-frame (if method? (cons (list 'this (car payload)) bindings) bindings)
                        (caddr fn)))
            ((eq? (car parsed-exp) 'new-class-exp) (list 'class (cdr parsed-exp)))
            ((eq? (car parsed-exp) 'constructor-exp)
             (define name (cadadr parsed-exp))
             (define class (check_type 'class (process (cadr parsed-exp))))
             (define props (car class))
             (define args (caddr parsed-exp))
             (unless (= (length props) (length args))
               (error (format "Wrong number of initial values for ~a: expected ~a, got ~a"
                              name (length props) (length args))))
             (define fields (map (lambda (p a) (list p (process a))) props args))
             ; The class definition travels with the heap object, so rebinding its
             ; name in a caller cannot change which methods an existing object has.
             (list 'object (create_heap_item (cons (list "#class" (list name class)) fields))))
            (else (displayln "ERROR: expression has not been supported yet."))
    ))
)

(provide (all-defined-out))