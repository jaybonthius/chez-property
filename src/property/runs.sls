(library (property runs)
  (export property-cases property-seed run-property)
  (import (chezscheme) (test)
          (property random) (property trials) (property report))

  (define most-skipped-per-case 10)

  (define property-cases
    (make-thread-parameter 100
      (lambda (x)
        (unless (and (fixnum? x) (fx> x 0))
          (assertion-violationf 'property-cases "~s is not a number of cases" x))
        x)))

  (define (seed? x) (and (or (fixnum? x) (bignum? x)) (>= x 0)))

  (define property-seed
    (make-thread-parameter 1
      (lambda (x)
        (unless (seed? x) (assertion-violationf 'property-seed "~s is not a seed" x))
        x)))

  ;; Chez's random starts with the same seed in every process.
  (define process-seed
    (let ([now (current-time 'time-utc)])
      (modulo (mix (+ (* (time-second now) 1000000000) (time-nanosecond now)) (get-process-id))
        1000000000)))

  (define (environment-number name accept?)
    (let ([text (getenv name)])
      (and text
           (not (string=? text ""))
           (let ([n (string->number text 10)])
             (unless (and n (accept? n))
               (errorf 'check-property "the environment variable ~a is ~s" name text))
             n))))

  (define (environment-seed)
    (if (equal? (getenv "CHECK_SEED") "random")
        process-seed
        (environment-number "CHECK_SEED" seed?)))

  (define (environment-case)
    (environment-number "CHECK_CASE" (lambda (n) (and (fixnum? n) (fx> n 0)))))

  ;; A nested property's cases come from the outer trial, and the variables are not for
  ;; it, so that running the outer case alone runs them again.
  (define (run-property position body)
    (let* ([outer (current-trial)]
           [seed (if outer
                     (nested-seed outer (property-seed))
                     (or (environment-seed) (property-seed)))]
           [p (make-property position seed outer body)]
           [only-case (and (not outer) (environment-case))]
           [cases (property-cases)]
           [heading (property-heading p)])
      (let loop ([n (or only-case 1)] [ran 0] [skipped 0])
        (cond
          [(fx= ran cases) (void)]
          [(fx= skipped (fx* most-skipped-per-case cases)) (report-skipped p cases ran skipped)]
          [else
           (let ([t (search-case p n (lambda (failure) (announce-failure! heading n failure)))])
             (cond
               [(trial-failure t) => (lambda (failure) (report-failed-case p heading n failure))]
               [(trial-overrun? t) (report-endless-case p n)]
               [only-case (void)]
               [(trial-skipped? t) (loop (fx+ n 1) ran (fx+ skipped 1))]
               [else (loop (fx+ n 1) (fx+ ran 1) skipped)]))])))))
