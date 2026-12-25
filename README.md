# chez-property

Property tests for Chez Scheme: a test states a rule, and the library makes the inputs, finds one that breaks the rule and shortens it.

```scheme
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
```

This writes to standard error:

```text
sort.sps:11:3: FAIL in sorting keeps every element
  case 2 failed; CHECK_SEED=1 CHECK_CASE=2 runs it alone
  shortest of 43 runs:
    xs = (0 0)
sort.sps:12:5: FAIL in sorting keeps every element > case 2
  expression: (length (sort-list xs))
  expected: 2
    actual: 1
```
