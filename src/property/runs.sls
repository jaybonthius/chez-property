(library (property runs)
  (export property-cases property-seed run-property)
  (import (chezscheme) (test)
          (property random) (property choices) (property cases) (property shrink) (property text))

  (define most-shrinking-runs 2000)
  (define most-candidates 20000)
  (define most-shrinking-seconds 10)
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
    (let ([t (current-time 'time-utc)])
      (modulo (mix (+ (* (time-second t) 1000000000) (time-nanosecond t)) (get-process-id))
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

  (define (plural n word) (format "~a ~a~a" n word (if (eqv? n 1) "" "s")))

  (define (write-drawn p title c)
    (let ([lines (reverse (case-lines c))])
      (if (null? lines)
          (display "  it drew no values\n" p)
          (begin
            (fprintf p "  ~a:\n" title)
            (for-each (lambda (line) (fprintf p "    ~a\n" line)) lines)))))

  (define (run-property position body)
    (let* ([outer (current-case)]
           [port (current-error-port)]
           [cases (property-cases)]
           ;; A nested property's cases come from the outer case, so that running that
           ;; case alone runs them again.
           [seed (if outer
                     (mix (case-seed outer) (property-seed))
                     (or (environment-seed) (property-seed)))]
           [only-case (and (not outer) (environment-case))])

      ;; The first case makes the simplest choices, as nothing is replayed.
      (define (run purpose n replayed limit announce)
        (let ([case-seed (mix seed n)])
          (run-case purpose case-seed
            (and (not replayed) (fx> n 1) (seeded-generator case-seed))
            (or replayed '#())
            limit position (string-append "case " (number->string n)) announce body)))

      (define (write-heading p n)
        (fprintf p "  case ~a failed" n)
        (unless outer (fprintf p "; CHECK_SEED=~a CHECK_CASE=~a runs it alone" seed n))
        (newline p))

      (define (write-shrunk p n first second)
        (define drawn (case-tape second))
        (define (attempt values-tried limit)
          (let ([c (run 'shrink n values-tried limit void)])
            (values (same-failure? (case-failure c) first) (case-tape c))))
        (let*-values ([(best runs stopped-by)
                       (shrink drawn attempt
                         most-shrinking-runs most-candidates most-shrinking-seconds)]
                      [(last)
                       (if (eq? best drawn)
                           second
                           (run 'report n (vector-map choice-value (tape-choices best)) #f void))])
          (if (same-failure? (case-failure last) first)
              (begin
                (write-drawn p
                  (case stopped-by
                    [(runs) (format "stopped after ~a runs; shortest so far" runs)]
                    [(candidates) (format "stopped after ~a candidates; shortest so far" most-candidates)]
                    [(seconds) (format "stopped after ~a s; shortest so far" most-shrinking-seconds)]
                    [else (format "shortest of ~a" (plural (+ runs 1) "run"))])
                  last)
                (display (failure-text (case-failure last)) p))
              (write-unrepeated p first second))))

      (define (write-unrepeated p first second)
        (write-drawn p "the failure does not always repeat; a second run drew" second)
        (display (failure-text first) p))

      (define (write-rest p n first)
        (let ([second (run 'report n #f #f void)])
          (cond
            [(not (same-failure? (case-failure second) first)) (write-unrepeated p first second)]
            ;; The outer property's search makes this one's cases smaller.
            [outer
             (write-drawn p "it drew" second)
             (display (failure-text (case-failure second)) p)]
            [else (write-shrunk p n first second)])))

      ;; Printed as soon as a check fails, since the rest of the body or a shorter input
      ;; may never end.
      (define announce
        (let ([text #f] [failed-case #f])
          (unless (failure-receiver)
            (parameterize ([failure-receiver (lambda (position raised report) (set! text report) #t)])
              (report-failure! position (lambda (p) (write-heading p failed-case)))))
          (lambda (n)
            (lambda ()
              (when text
                (set! failed-case n)
                (put-string port (text))
                (flush-output-port port))))))

      (define (report n first)
        (if (failure-receiver)
            (report-failure! position
              (lambda (p) (write-heading p n) (write-rest p n first)))
            (begin
              (put-string port
                (call-with-string-output-port (lambda (p) (write-rest p n first))))
              (flush-output-port port))))

      (define (report-skipped ran skipped)
        (report-failure! position
          (lambda (p)
            (fprintf p "  ~a of ~a ran and ~a were skipped" ran (plural cases "case") skipped)
            (unless outer (fprintf p "; CHECK_SEED=~a does so again" seed))
            (newline p))))

      (let loop ([n (or only-case 1)] [ran 0] [skipped 0])
        (cond
          [(fx= ran cases) (void)]
          [(fx= skipped (fx* most-skipped-per-case cases)) (report-skipped ran skipped)]
          [else
           (let ([c (run 'search n #f #f (announce n))])
             (cond
               [(case-failure c) => (lambda (first) (report n first))]
               [only-case (void)]
               [(case-skipped? c) (loop (fx+ n 1) ran (fx+ skipped 1))]
               [else (loop (fx+ n 1) (fx+ ran 1) skipped)]))])))))
