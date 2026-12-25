(library (property report)
  (export property-heading announce-failure! report-failed-case report-endless-case report-skipped)
  (import (chezscheme) (test) (property choices) (property trials) (property shrink))

  (define most-shrinking-runs 2000)
  (define most-candidates 20000)
  (define most-shrinking-seconds 10)

  (define (plural n word) (format "~a ~a~a" n word (if (eqv? n 1) "" "s")))

  ;; The variables do not reach a nested property.
  (define (replay-hint p n)
    (if (property-outer p)
        ""
        (format "; CHECK_SEED=~a CHECK_CASE=~a runs it alone" (property-run-seed p) n)))

  (define (write-heading port p n failure)
    (fprintf port "  case ~a failed~a~a\n" n
      (if (failure-position failure) (apply format " at ~a:~a:~a" (failure-position failure)) "")
      (replay-hint p n)))

  (define (write-drawn port title t)
    (let ([lines (reverse (trial-lines t))])
      (if (null? lines)
          (display "  it drew no values\n" port)
          (begin
            (fprintf port "  ~a:\n" title)
            (for-each (lambda (line) (fprintf port "    ~a\n" line)) lines)))))

  (define (write-failure port title t)
    (write-drawn port title t)
    (display (failure-text (trial-failure t)) port))

  (define (write-unrepeated port first second)
    (write-drawn port "the failure does not always repeat; a second run drew" second)
    (display (failure-text first) port))

  (define (write-shrunk port p n first second)
    (define drawn (source-tape second))
    (define (attempt values limit)
      (let ([t (replay-case p n values limit)])
        (and (same-failure? (trial-failure t) first) (source-tape t))))
    (let*-values ([(best runs stopped-by)
                   (shrink drawn attempt
                     most-shrinking-runs most-candidates most-shrinking-seconds)]
                  [(last)
                   (if (eq? best drawn)
                       second
                       (report-replayed-case p n (vector-map choice-value (tape-choices best))))])
      (if (same-failure? (trial-failure last) first)
          (write-failure port
            (case stopped-by
              [(runs) (format "stopped after ~a runs; shortest so far" runs)]
              [(candidates) (format "stopped after ~a candidates; shortest so far" most-candidates)]
              [(seconds) (format "stopped after ~a s; shortest so far" most-shrinking-seconds)]
              [else (format "shortest of ~a" (plural (+ runs 1) "run"))])
            last)
          (write-unrepeated port first second))))

  (define (write-rest port p n first)
    (let ([second (report-case p n)])
      (cond
        [(not (same-failure? (trial-failure second) first)) (write-unrepeated port first second)]
        ;; The outer property's search makes this one's cases smaller.
        [(property-outer p) (write-failure port "it drew" second)]
        [else (write-shrunk port p n first second)])))

  (define-record-type heading
    (sealed #t)
    (fields port text))

  ;; A failure comes while the port and the name of the test are the body's, so the report
  ;; that chez-test makes of the property's own is taken before.
  (define (property-heading p)
    (and (not (failure-receiver))
         (let ([n #f] [failure #f] [report #f])
           (parameterize ([failure-receiver (lambda (position raised text) (set! report text) #t)])
             (report-failure! (property-position p)
               (lambda (port) (write-heading port p n failure))))
           (make-heading (current-error-port)
             (lambda (failed-case first-failure)
               (set! n failed-case)
               (set! failure first-failure)
               (report))))))

  ;; Ports are not thread-safe, and properties may run in several threads.
  (define port-mutex (make-mutex))
  (define last-heading #f)

  (define (write-text! h text)
    (put-string (heading-port h) text)
    (flush-output-port (heading-port h)))

  ;; h is #f when another library or an outer property receives this one's failure.
  (define (announce-failure! h n failure)
    (when h
      (with-mutex port-mutex
        (set! last-heading h)
        (write-text! h ((heading-text h) n failure)))))

  (define (report-failed-case p h n failure)
    (if h
        (let ([rest (call-with-string-output-port
                      (lambda (port) (write-rest port p n failure)))])
          (with-mutex port-mutex
            (unless (eq? last-heading h)
              (write-text! h ((heading-text h) n failure)))
            (set! last-heading #f)
            (write-text! h rest)))
        (report-failure! (property-position p)
          (lambda (port)
            (write-heading port p n failure)
            (write-rest port p n failure)))))

  (define (report-endless-case p n)
    (report-failure! (property-position p)
      (lambda (port)
        (fprintf port "  case ~a drew more than ~a values~a\n" n most-choices (replay-hint p n)))))

  (define (report-skipped p cases ran skipped)
    (report-failure! (property-position p)
      (lambda (port)
        (fprintf port "  ~a of ~a ran and ~a were skipped" ran (plural cases "case") skipped)
        (unless (property-outer p)
          (fprintf port "; CHECK_SEED=~a does so again" (property-run-seed p)))
        (newline port)))))
