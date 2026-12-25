(import (chezscheme) (test) (property))

(define (insert x xs)
  (cond
    [(or (null? xs) (< x (car xs))) (cons x xs)]
    [(= x (car xs)) xs]
    [else (cons (car xs) (insert x (cdr xs)))]))
(define (sort-list xs) (fold-right insert '() xs))

(test "sorting keeps every element"
  (check-property ([xs (list-of (integer-in 0 99) 0 20)])
    (check-equal? (length xs) (length (sort-list xs)))))
