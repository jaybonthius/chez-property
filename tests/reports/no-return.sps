(import (chezscheme) (test) (property))

;; A failed check does not end the body, and what follows may never end or, as here,
;; end the process.
(test "a body that ends the process after a failed check"
  (check-property ([x (integer-in 0 1000)])
    (check (< x 30))
    (unless (< x 30) (exit 0))))
