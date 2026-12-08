#lang racket
(require "util.rkt")

(define
    heap
    '()
)

(define
    heap_counter 0
)

;function generating new id based on heap_counter
(define
    generate_new_id
    (lambda ()
        ;"#counter"
        (string->symbol (string-append "#" (number->string heap_counter)))
    )
)

;function create-item. 1. generate a new id. 2 link the id with the value
(define
    create_heap_item
    (lambda(value)
        (
            let*
            (
                (new_id (generate_new_id))
                (new_item (list new_id value))
                (new_heap (cons new_item heap))
            )
            ;1. add the item to heap -> create a new heap, and replace the heap. 2. increment the id
            (begin
                (set! heap new_heap)
                (set! heap_counter (+ heap_counter 1))
                new_id
            )
        ))
)

;function read-item, return the value based on the id
(define
    read_heap_item
    (lambda(key)
        (letrec
            (
                (read_helper (lambda(key_id heap_stack)
                    (cond
                        ((null? heap_stack) (error "The heap item is not existed"))
                        ((and
                            (eq? key_id (car (car heap_stack)))
                            (eq? '|#empty| (cadr (car heap_stack)))) (error "The heap item has been deleted"))
                        ((eq? key_id (car (car heap_stack))) (cadr (car heap_stack)))
                        (else (read_helper key_id (cdr heap_stack)))
                    )
                ))
            )
            (read_helper key heap)
        )
    )
)

;function update-item. 1. create a the pair with old id and the new value. 2. assign the new heap including with the updates
;0. given id, how do we know it is existed in the heap: #0 -> "#0" -> substring -> "0" -> number -> compare
;1. find the id, update the heap
;2. find the id, but the item has been removed we can ignore it, but we also can add the error
;3. not find the id: error
(define
    update_heap_item
    (lambda (key_id value)
        (letrec
            (
                (string_key (symbol->string key_id))
                (check_heap_id? (lambda (key)
                    (<= (string->number (substring string_key 1 (string-length string_key))) heap_counter)
                ))
                (update_item (lambda (left right)
                    (cond
                        ((null? right) (error "Heap id has not found."))
                        ((eq? (car (car right)) key_id)
                            (append left (cons (list key_id value) (cdr right))))
                        (else (update_item (append left (list (car right))) (cdr right)))
                    ))
                )
            )
            (if (check_heap_id? key_id)
                (set! heap (update_item '() heap))
                (error "Heap id is not in the range.")
            )
        )
    )
)


;function delete-item. 1. create the pair with old id, and "#empty". 2 set the heap
(define
    delete_heap_item
    (lambda (key_id)
        (update_heap_item key_id '|#empty|)
    )
)


 ; Language variables carry tagged object IDs, not copies of the field list.
(define (object-id receiver)
  (when (equal? receiver '(empty |#empty|))
    (error "Cannot use None as an object"))
  (check_type 'object receiver))

(define (object-field receiver property)
  (define object (read_heap_item (object-id receiver)))
  (define value (resolve (cdr object) property))
  (if (void? value) (error (format "Unknown property: ~a" (cadr property))) value))

(define (set-object-field! receiver property value)
  (define id (object-id receiver))
  (define object (read_heap_item id))
  ; update_scope normally adds missing keys; object fields cannot grow that way.
  (when (void? (resolve (cdr object) property))
    (error (format "Unknown property: ~a" (cadr property))))
  (update_heap_item id (cons (car object) (update_scope (cdr object) property value))))

(define (object-class receiver)
  (cadar (read_heap_item (object-id receiver))))

(define (get_obj_property name property)
  (object-field (resolve_env environment name) property))
(define (set_obj_property name property value)
  (set-object-field! (resolve_env environment name) property value))
(define (get_obj_class name)
  (car (object-class (resolve_env environment name))))

(provide (all-defined-out))
