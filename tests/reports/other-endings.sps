(import (chezscheme) (test) (property))

(define small (integer-in 0 1000))

(test "too many cases skipped"
  (parameterize ([property-cases 10] [property-seed 5])
    (check-property ([x small])
      (assume (= x 777)))))

(test "a failure that does not repeat"
  (let ([runs 0])
    (check-property ([x small] [y small])
      (set! runs (+ runs 1))
      (check-equal? 1 (if (= runs 5) 2 1)))))

(test "a property inside a property"
  (check-property ([x small])
    (check-property ([y small])
      (check (< (+ x y) 1500)))))

(test "a test inside a property"
  (check-property ([x small])
    (test "inner"
      (check (< x 30)))))

(test "too many inner cases skipped"
  (check-property ([x small])
    (parameterize ([property-cases 1])
      (check-property ([y small]) (assume (< x 9))))))
