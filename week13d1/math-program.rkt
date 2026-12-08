#lang racket

;; This is source in the course language, not an implementation in Racket.
;; Each FibEntry links to the previous entry. None ends the chain.
(define math-program
  '(main
     (cls FibEntry (index value previous) ())
     (cls Math (head slow-work cache-work)
       ((func slow (n)
          (((this -> slow-work) = ((this -> slow-work) + 1))
           (ask (n <= 1)
                ((return n))
                ((return ((call (this --> slow) ((n - 1))) +
                          (call (this --> slow) ((n - 2)))))))))
        (func cached (n)
          ((ask ((this -> head) === None)
                (((this -> head) = (new FibEntry 0 0 None))
                 ((this -> head) = (new FibEntry 1 1 (this -> head)))
                 ((this -> cache-work) = 2))
                ())
           (while (((this -> head) -> index) < n)
             (((this -> head) =
               (new FibEntry (((this -> head) -> index) + 1)
                             (((this -> head) -> value) + (((this -> head) -> previous) -> value))
                             (this -> head)))
              ((this -> cache-work) = ((this -> cache-work) + 1))))
           (node = (this -> head))
           (while ((node -> index) > n)
             ((node = (node -> previous))))
           (return (node -> value))))))
     (math = (new Math None 0 0))))

(provide math-program)
