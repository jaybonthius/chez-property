(import (chezscheme) (test) (property))

(test "too many runs"
  (check-property ([xs (list-of (integer-in 1 1000) 0 200)])
    (check (< (length (filter (lambda (x) (> x 5)) xs)) 60))))

(test "too many candidates"
  (check-property ([xs (list-of (integer-in 1 1000) 300 300)])
    (check (not (memv 777 xs)))))

;; Only the first input that is not the simplest fails, so every candidate passes.
(test "too many seconds"
  (let ([failing #f])
    (check-property ([xs (list-of (integer-in 0 99) 0 60)])
      (when (> (length xs) 30)
        (unless failing (set! failing xs))
        (sleep (make-time 'time-duration 200000000 0))
        (check (not (equal? xs failing)))))))
