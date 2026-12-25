(library (property cases)
  (export run-case case-failure case-skipped? case-tape case-lines
          failure-text same-failure?

          current-case case-seed running-case generating-case
          draw draw-binding draw-argument open-step close-step
          assume after-case)
  (import (except (chezscheme) case) (test) (property random) (property choices) (property text))

  ;; purpose is search, shrink or report. A search records nothing, so that a passing
  ;; case is cheap, and only a report writes values.
  (define-record-type case
    (parent source)
    (sealed #t)
    (fields purpose seed
            (mutable outcome) (mutable failure) (mutable ended?)
            (mutable cleanups) (mutable lines) (mutable draws))
    (protocol
      (lambda (new)
        (lambda (purpose seed prng replayed limit)
          ((new prng replayed limit (not (eq? purpose 'search)))
           purpose seed #f #f #f '() '() 0)))))

  (define-record-type failure
    (sealed #t)
    (fields key (mutable text)))

  (define (case-skipped? c) (eq? (case-outcome c) 'skipped))
  (define (case-tape c) (source-tape c))

  (define current-case (make-thread-parameter #f))

  (define (running-case who)
    (let ([c (current-case)])
      (unless (and c (source-open? c))
        (assertion-violation who "no property is running a case"))
      ;; Another thread's choices would be recorded in the scheduler's order, and its
      ;; escape would run this thread's continuation.
      (unless (eqv? (source-thread c) (get-thread-id))
        (assertion-violation who "called in another thread than the property's"))
      c))

  (define-syntax this-file
    (lambda (x)
      (syntax-case x ()
        [(k)
         (let ([a (syntax->annotation x)])
           (datum->syntax #'k
             (and a (source-file-descriptor-path (source-object-sfd (annotation-source a))))))])))

  (define library-paths
    (let* ([here (this-file)] [directory (and here (path-parent here))])
      (if here
          (cons (string-append directory ".sls")
                (map (lambda (name) (string-append directory "/" name ".sls"))
                     '("cases" "choices" "generators" "steps" "random" "runs")))
          '())))

  ;; The irritants are often the generated values, and so is a message built from them,
  ;; so they change as an input shrinks.
  (define (raise-key x)
    (if (condition? x)
        (list
          (map record-rtd (simple-conditions x))
          (and (who-condition? x) (condition-who x))
          (and (message-condition? x)
               (or (format-condition? x)
                   (and (irritants-condition? x) (pair? (condition-irritants x))))
               (condition-message x)))
        'not-a-condition))

  (define (same-failure? a b)
    (and a b (equal? (failure-key a) (failure-key b))))

  (define receive-mutex (make-mutex))

  ;; A thread the body left behind can fail a check after the case has ended.
  (define (receive-failure! c announce position raised text)
    (let-values ([(taken? first)
                  (with-mutex receive-mutex
                    (cond
                      [(case-ended? c) (values #f #f)]
                      [(case-failure c) (values #t #f)]
                      [else
                       (let ([f (make-failure (list position (and raised (raise-key (unbox raised)))) #f)])
                         (case-failure-set! c f)
                         (values #t f))]))])
      (when (and first (not (eq? (case-purpose c) 'shrink)))
        (announce)
        (failure-text-set! first (attempted-text text)))
      taken?))

  ;; A case is left at assume or at a draw through its stop continuation, not by a
  ;; raise, so that no handler in the body can stop it.
  (define (run-case purpose seed prng replayed limit position name announce body)
    (define c (make-case purpose seed prng replayed limit))
    (define (run thunk) (run-test position name thunk library-paths))
    (parameterize ([current-case c]
                   [failure-receiver
                    (lambda (position raised text)
                      (receive-failure! c announce position raised text))])
      (case-outcome-set! c
        (call/cc
          (lambda (stop)
            (source-stop-set! c stop)
            (run
              (lambda ()
                (call-with-values body
                  (case-lambda
                    [(x)
                     (unless x
                       (report-failure! position
                         (lambda (p) (display "  the body returned #f\n" p))))]
                    [results (void)]))))
            'finished)))
      (unless (source-open? c)
        (assertion-violation 'check-property "a case that had ended was entered again"))
      (source-open?-set! c #f)
      (for-each run (case-cleanups c)))
    (with-mutex receive-mutex (case-ended?-set! c #t))
    ;; The tape of a case stopped for too many choices is not all that the body asks for.
    (when (eq? (case-outcome c) 'overrun) (case-failure-set! c #f))
    c)

  (define (assume x)
    (unless x ((source-stop (running-case 'assume)) 'skipped)))

  (define (after-case thunk)
    (unless (procedure? thunk)
      (assertion-violationf 'after-case "~s is not a procedure" thunk))
    (let ([c (running-case 'after-case)])
      (case-cleanups-set! c (cons thunk (case-cleanups c)))))

  (define generating (list 'generating))

  ;; A mark ends with the generator however the generator is left. It names the case, so
  ;; that a property inside a generator starts outside one.
  (define (generating? c)
    (eq? (continuation-marks-first (current-continuation-marks) generating #f) c))

  (define (generating-case who)
    (let ([c (running-case who)])
      (unless (generating? c)
        (assertion-violation who "a generator is called with draw"))
      c))

  (define (draw-noting who g note!)
    (let ([c (running-case who)])
      (unless (procedure? g)
        (assertion-violationf who "~s is not a generator" g))
      (let ([x (with-continuation-mark generating c (g))])
        (when (reporting? c) (note! c (value->text x)))
        x)))

  (define (reporting? c)
    (and (eq? (case-purpose c) 'report) (not (generating? c))))

  (define (add-line! c line) (case-lines-set! c (cons line (case-lines c))))

  (define (draw g)
    (draw-noting 'draw g
      (lambda (c text)
        (case-draws-set! c (fx+ (case-draws c) 1))
        (add-line! c (format "draw ~a = ~a" (case-draws c) text)))))

  (define (draw-binding name g)
    (draw-noting 'check-property g
      (lambda (c text) (add-line! c (format "~s = ~a" name text)))))

  ;; A step's line grows as its arguments are drawn, so that when a generator raises,
  ;; the report has the arguments before it.
  (define (extend-line! c text)
    (let ([lines (case-lines c)])
      (case-lines-set! c (cons (string-append (car lines) text) (cdr lines)))))

  (define (open-step c name)
    (when (reporting? c) (add-line! c (format "(~s" name))))
  (define (draw-argument g)
    (draw-noting 'do-steps g (lambda (c text) (extend-line! c (string-append " " text)))))
  (define (close-step c)
    (when (reporting? c) (extend-line! c ")"))))
