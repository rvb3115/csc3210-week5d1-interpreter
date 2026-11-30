#lang racket
(require "util.rkt")

(provide heap heap_counter generate-id create-item read-item update-item delete-item)

(define heap '())
(define heap_counter 0)
(define deleted-value '|#empty|)

(define (generate-id)
  (set! heap_counter (add1 heap_counter))
  (string->symbol (format "#~a" heap_counter)))

(define (create-item value)
  (require-tagged value)
  (define id (generate-id))
  (set! heap (cons (list id value) heap))
  id)

;; resolve returns host void only for a missing key; the tombstone denotes a
;; key that exists but is no longer usable.
(define (live-value id)
  (define value (resolve heap id))
  (cond
    [(void? value) (error (format "Heap error: ~a does not exist" id))]
    [(eq? value deleted-value) (error (format "Heap error: ~a has been deleted" id))]
    [else value]))

(define (read-item id)
  (live-value id))

(define (update-item id value)
  (live-value id)
  (require-tagged value)
  (set! heap (update_pair '() heap id value)))

(define (delete-item id)
  (live-value id)
  (set! heap (update_pair '() heap id deleted-value)))
