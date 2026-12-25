(import (chezscheme) (test) (property) (property choices) (property shrink))

(include "tests/reported.ss")

(define (tape-of numbers high)
  (let ([s (make-source #f numbers #f #t)])
    (vector-for-each (lambda (x) (choose s 0 high 0 (g) #f)) numbers)
    (source-tape s)))

(define (shrunk numbers high fails? most-runs most-candidates most-seconds)
  (define (attempt numbers size)
    (and (<= (vector-length numbers) size) (fails? numbers) (tape-of numbers high)))
  (let-values ([(best runs stopped-by)
                (shrink (tape-of numbers high) attempt most-runs most-candidates most-seconds)])
    (list (vector-map choice-value (tape-choices best)) runs stopped-by)))

(define (now) (current-time 'time-monotonic))
(define (seconds-since t)
  (let ([d (time-difference (now) t)]) (+ (time-second d) (/ (time-nanosecond d) 1e9))))

(define (vector-member? x v) (and (memv x (vector->list v)) #t))

(define numbers (list->vector (map (lambda (i) (+ 1 (modulo (* i 7919) 1000))) (iota 300))))
(define (always-long? values) (= (vector-length values) 300))

(test "17: shrinking ends at its number of runs"
  (let ([result (shrunk numbers 1000 (lambda (v) (and (always-long? v) (vector-member? 583 v))) 20 100000 100)])
    (check-equal? 20 (cadr result))
    (check-equal? 'runs (caddr result))))

(test "17: shrinking ends at its number of candidates, repeats among them"
  (let ([result (shrunk numbers 1000 (lambda (v) (and (always-long? v) (vector-member? 583 v))) 100000 60 100)])
    (check (<= (cadr result) 60))
    (check-equal? 'candidates (caddr result))))

(test "17: shrinking ends at its number of seconds, however large the input is"
  (define size 200000)
  (define large (list->vector (iota size)))
  (define started (now))
  (define result
    (shrunk large size (lambda (v) (and (= (vector-length v) size) (vector-member? 777 v)))
      1000000 1000000 1))
  (check-equal? 'seconds (caddr result))
  (check-compare >= 6 (seconds-since started)))

(test "17: shrinking that has nothing left to try says that no bound stopped it"
  (check-equal? '(#(583 0 0) #f)
    (let ([result (shrunk numbers 1000
                    (lambda (v) (and (>= (vector-length v) 3) (vector-member? 583 v)))
                    2000 20000 10)])
      (list (car result) (caddr result)))))

(test "18: a very large value shrinks without running out of memory or stack"
  (define started (now))
  (for-each
    (lambda (size)
      (let ([report
             (report-of
               (lambda ()
                 (check-property ([x (list-of (integer-in 0 1000) 0 size)])
                   (< (length (filter (lambda (n) (= n 777)) x)) 2))))])
        (check-equal? '(777 777) (reported-value 'x report))))
    '(10000 100000))
  (check-compare >= 20 (seconds-since started)))

(test "18: a long list of fixed length shrinks although it has more numbers than there are runs"
  (check-equal? '(777)
    (remv 1
      (reported-value 'x
        (report-of
          (lambda ()
            (parameterize ([property-cases 1000])
              (check-property ([x (list-of (integer-in 1 900) 1500 1500)])
                (check (not (memv 777 x)))))))))))

(test "18: a very deep value shrinks"
  (define (nested-to depth)
    (lambda () (let loop ([i (draw (integer-in 0 depth))] [x '()]) (if (= i 0) x (loop (- i 1) (list x))))))
  (define (depth-of x) (let loop ([x x] [n 0]) (if (null? x) n (loop (car x) (+ n 1)))))
  (define (chain depth)
    (lambda ()
      (if (= depth 0)
          '()
          (draw (weighted (cons 1 (constant '())) (cons 5000 (mapped list (chain (- depth 1)))))))))
  (check-equal? 50
    (depth-of
      (reported-value 'x
        (report-of
          (lambda () (check-property ([x (nested-to 100000)]) (< (depth-of x) 50)))))))
  (check-equal? 50
    (depth-of
      (reported-value 'x
        (report-of
          (lambda () (check-property ([x (chain 5000)]) (< (depth-of x) 50))))))))
