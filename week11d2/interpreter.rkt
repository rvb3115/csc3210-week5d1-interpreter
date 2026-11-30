#lang racket
(require "util.rkt")

; The nearest function owns this slot. Missing is a host-only lookup sentinel;
; every stored slot and every successful process result is a tagged value.
(define (has_returned)
  (define ret (resolve_env environment '|#return|))
  (not (or (void? ret) (equal? ret no-return))))

; Restore local scopes even if a type check or a function call raises an error.
(define (with_scope local-scope thunk)
  (dynamic-wind
    (lambda () (push_scope_to_environment local-scope))
    thunk
    pop_scope_from_environment))

(define (condition-value expression)
  (check_type 'bool (process expression)))

(define (print-value value)
  (require-tagged value)
  (displayln
   (case (car value)
     [(bool) (if (cadr value) "True" "False")]
     [(void) "void"]
     [else (cadr value)]))
  tagged-void)

(define (process parsed-exp)
  (cond
    [(or (void? parsed-exp) (null? parsed-exp))
     (error 'process "empty or invalid parsed expression")]
    [(eq? 'var-exp (car parsed-exp))
     (define value (resolve_env environment (cadr parsed-exp)))
     (if (void? value) tagged-void value)]
    [(memq (car parsed-exp) '(num-exp string-exp bool-exp))
     (cadr parsed-exp)]
    [(eq? 'assign-exp (car parsed-exp))
     (wolf_env environment (cadr (caadr parsed-exp))
               (process (cadadr parsed-exp)))
     tagged-void]
    [(eq? 'math-exp (car parsed-exp))
     (do_math (cadr parsed-exp)
              (process (caddr parsed-exp))
              (process (cadddr parsed-exp)))]
    [(eq? 'boolean-exp (car parsed-exp))
     (if (void? (cadddr parsed-exp))
         (list 'bool (not (check_type 'bool (process (caddr parsed-exp)))))
         (calculate_boolean (cadr parsed-exp)
                            (process (caddr parsed-exp))
                            (process (cadddr parsed-exp))))]
    [(eq? 'func-exp (car parsed-exp))
     ; Evaluate arguments in the caller, then bind their tagged values locally.
     (define new_scope
       (map (lambda (pair) (list (cadr (car pair)) (process (cadr pair))))
            (cadr parsed-exp)))
     (with_scope
      (cons (list '|#return| no-return) new_scope)
      (lambda ()
        (process (caddr parsed-exp))
        (define ret (resolve_env environment '|#return|))
        (if (equal? ret no-return) tagged-void ret)))]
    [(eq? 'ask-exp (car parsed-exp))
     (if (condition-value (cadr parsed-exp))
         (process (caddr parsed-exp))
         (process (cadddr parsed-exp)))]
    [(eq? 'bulk-exp (car parsed-exp))
     ; Legacy block form: return its final tagged value, or tagged void.
     (let loop ([expressions (cdr parsed-exp)] [last-value tagged-void])
       (if (or (null? expressions) (has_returned))
           last-value
           (loop (cdr expressions) (process (car expressions)))))]
    [(eq? 'list-exp (car parsed-exp))
     (let loop ([expressions (cdr parsed-exp)])
       (cond
         [(or (null? expressions) (has_returned)) tagged-void]
         [else (process (car expressions)) (loop (cdr expressions))]))]
    [(eq? 'while-exp (car parsed-exp))
     (let loop ()
       (when (and (not (has_returned)) (condition-value (cadr parsed-exp)))
         (with_scope '() (lambda () (process (caddr parsed-exp))))
         (loop)))
     tagged-void]
    [(eq? 'do-while-exp (car parsed-exp))
     (let loop ()
       (unless (has_returned)
         (with_scope '() (lambda () (process (cadr parsed-exp))))
         (when (and (not (has_returned)) (condition-value (caddr parsed-exp)))
           (loop))))
     tagged-void]
    [(eq? 'for-exp (car parsed-exp))
     (with_scope
      '()
      (lambda ()
        (process (cadr parsed-exp))
        ; Preserve the starter's translation into while: body, then step.
        (process (list 'while-exp (caddr parsed-exp)
                       (append (cadr (cdddr parsed-exp))
                               (cdr (cadddr parsed-exp)))))))
     tagged-void]
    [(eq? 'return-exp (car parsed-exp))
     (when (void? (resolve_env environment '|#return|))
       (error 'return "return outside a function"))
     (define value (process (cadr parsed-exp)))
     (wolf_env environment '|#return| value)
     value]
    [(eq? 'fire-exp (car parsed-exp))
     (print-value (process (cadr parsed-exp)))]
    [(eq? 'new-func-exp (car parsed-exp))
     (list 'func parsed-exp)]
    [(eq? 'call-exp (car parsed-exp))
     (define func (check_type 'func (process (cadr parsed-exp))))
     (process (list 'func-exp
                    (create_pair_list '() (cadr func) (caddr parsed-exp))
                    (caddr func)))]
    [else (error 'process "unsupported expression: ~e" parsed-exp)]))

(provide (all-defined-out))
