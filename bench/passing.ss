(import (chezscheme) (test) (property))

(define sink 0)
(define (use! xs) (set! sink (fx+ sink (length xs))))

(define (nanoseconds t) (+ (* 1000000000 (time-second t)) (time-nanosecond t)))
(define (allocated) (+ (bytes-allocated) (bytes-deallocated)))

;; The best of five, each repeated until it has run long enough to time.
(define (measure name cases thunk)
  (let ([repeats (max 1 (quotient 200000 cases))])
    (collect)
    (let loop ([k 0] [best +inf.0] [bytes 0])
      (if (= k 5)
          (printf "| ~a | ~a | ~,3f | ~,2f | ~a |\n" name cases (/ best 1e6)
            (/ best cases 1000.0) (exact (round (/ bytes cases))))
          (let ([before (allocated)] [t (current-time 'time-thread)])
            (do ([i 0 (fx+ i 1)]) ((fx= i repeats)) (thunk))
            (let ([t (nanoseconds (time-difference (current-time 'time-thread) t))])
              (loop (+ k 1) (min best (/ t repeats 1.0))
                (/ (- (allocated) before) repeats 1.0))))))))

(define (bare-loop cases)
  (do ([i 0 (fx+ i 1)]) ((fx= i cases))
    (use! (let loop ([n (random 21)] [xs '()])
            (if (fx= n 0) xs (loop (fx- n 1) (cons (random 1001) xs)))))))

(define numbers (list-of (integer-in 0 1000) 0 20))

(define (add-and-remove)
  (let ([items '()])
    (do-steps 20
      [(add [x (integer-in 0 1000)]) (set! items (cons x items))]
      [(remove) (where (pair? items)) (set! items (cdr items))]
      [always (check (list? items))])))

(printf "| Property | Cases | ms | µs a case | Bytes a case |\n|---|--:|--:|--:|--:|\n")
(for-each
  (lambda (cases)
    (property-cases cases)
    (measure "bare loop, lists of up to 20 integers" cases (lambda () (bare-loop cases)))
    (measure "the same lists, one check" cases
      (lambda () (check-property ([xs numbers]) (use! xs) (check (list? xs)))))
    (measure "nothing drawn" cases (lambda () (check-property () #t)))
    (measure "up to 20 steps, a check after each" cases
      (lambda () (check-property () (add-and-remove)))))
  '(100 100000))
