(library (property trials)
  (export make-property property-position property-run-seed property-outer nested-seed

          search-case report-case report-replayed-case replay-case most-choices

          trial-failure trial-skipped? trial-overrun? trial-lines
          failure-position failure-text same-failure?

          current-trial running-trial generating-trial library-paths
          draw draw-binding draw-argument open-step close-step
          assume after-case)
  (import (chezscheme) (test) (property random) (property choices) (property text))

  (define-record-type property
    (sealed #t)
    (fields position run-seed outer body))

  ;; Only a report writes values, so that a passing case is cheap.
  (define-record-type trial
    (parent source)
    (sealed #t)
    (fields seed writes?
            (mutable outcome) (mutable failure) (mutable ended?)
            (mutable cleanups) (mutable lines) (mutable draws))
    (protocol
      (lambda (new)
        (lambda (seed prng replayed limit recording? writes?)
          ((new prng replayed limit recording?) seed writes? #f #f #f '() '() 0)))))

  (define-record-type failure
    (sealed #t)
    (fields position raise-key (mutable text)))

  (define (trial-skipped? t) (eq? (trial-outcome t) 'skipped))
  (define (trial-overrun? t) (eq? (trial-outcome t) 'overrun))

  (define (nested-seed outer seed) (mix (trial-seed outer) seed))

  (define current-trial (make-thread-parameter #f))

  (define (running-trial who)
    (let ([t (current-trial)])
      (unless (and t (source-open? t))
        (assertion-violation who "no property is running a case"))
      ;; Another thread's choices would be recorded in the scheduler's order, and its
      ;; escape would run this thread's continuation.
      (unless (eqv? (source-thread t) (get-thread-id))
        (assertion-violation who "called in another thread than the property's"))
      t))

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
                     '("choices" "generators" "random" "report" "runs" "search" "shrink" "steps"
                       "text" "trials")))
          '())))

  ;; The irritants are often the generated values, and so is a message built from them,
  ;; so they change as an input shrinks. A raised string can be such a message too.
  (define (raise-key x)
    (cond
      [(condition? x)
       (list
         (map record-rtd (simple-conditions x))
         (and (who-condition? x) (condition-who x))
         (and (message-condition? x)
              (or (format-condition? x)
                  (and (irritants-condition? x) (pair? (condition-irritants x))))
              (condition-message x)))]
      [(symbol? x) x]
      [else 'not-a-condition]))

  (define (same-failure? a b)
    (and a b
         (equal? (failure-position a) (failure-position b))
         (equal? (failure-raise-key a) (failure-raise-key b))))

  (define receive-mutex (make-mutex))

  ;; A thread the body left behind can fail a check after the case has ended.
  (define (receive-failure! t first-failed position raised text)
    (let-values ([(taken? first)
                  (with-mutex receive-mutex
                    (cond
                      [(trial-ended? t) (values #f #f)]
                      [(trial-failure t) (values #t #f)]
                      [else
                       (let ([f (make-failure position (and raised (raise-key (unbox raised))) #f)])
                         (trial-failure-set! t f)
                         (values #t f))]))])
      (when first (first-failed first text))
      taken?))

  ;; A case is left at assume or at a draw through its stop continuation, not by a
  ;; raise, so that no handler in the body can stop it.
  (define (run-case p n t first-failed)
    (define position (property-position p))
    (define name (string-append "case " (number->string n)))
    (define (run thunk) (run-test position name thunk library-paths))
    (parameterize ([current-trial t]
                   [failure-receiver
                    (lambda (position raised text)
                      (receive-failure! t first-failed position raised text))])
      (trial-outcome-set! t
        (call/cc
          (lambda (stop)
            (source-stop-set! t stop)
            (run
              (lambda ()
                (call-with-values (property-body p)
                  (case-lambda
                    [(x)
                     (unless x
                       (report-failure! position
                         (lambda (port) (display "  the body returned #f\n" port))))]
                    [results (void)]))))
            'finished)))
      (unless (source-open? t)
        (assertion-violation 'check-property "a case that had ended was entered again"))
      (source-open?-set! t #f)
      (for-each run (trial-cleanups t)))
    (with-mutex receive-mutex (trial-ended?-set! t #t))
    t)

  (define (write-text! f text) (failure-text-set! f (attempted-text text)))

  ;; A recursive generator that makes more than one of itself on average never ends.
  (define most-choices 1000000)

  ;; The first case replays nothing, so every choice in it is the simplest.
  (define (new-trial p n replayed limit recording? writes?)
    (let ([seed (mix (property-run-seed p) n)])
      (make-trial seed (and (not replayed) (fx> n 1) (seeded-prng seed)) (or replayed '#())
        limit recording? writes?)))

  ;; failed! gets the first failure as soon as it comes, since the body may never end.
  (define (search-case p n failed!)
    (run-case p n (new-trial p n #f most-choices #f #f)
      (lambda (f text) (failed! f) (write-text! f text))))

  (define (report-case p n)
    (run-case p n (new-trial p n #f most-choices #t #t) write-text!))

  (define (report-replayed-case p n values)
    (run-case p n (new-trial p n values most-choices #t #t) write-text!))

  (define (replay-case p n values limit)
    (let ([t (run-case p n (new-trial p n values limit #t #f) (lambda (f text) (void)))])
      ;; What was recorded of a trial that was stopped is not all that its body asks for.
      (when (trial-overrun? t) (trial-failure-set! t #f))
      t))

  (define (assume x)
    (unless x ((source-stop (running-trial 'assume)) 'skipped)))

  (define (after-case thunk)
    (unless (procedure? thunk)
      (assertion-violationf 'after-case "~s is not a procedure" thunk))
    (let ([t (running-trial 'after-case)])
      (trial-cleanups-set! t (cons thunk (trial-cleanups t)))))

  (define generating (list 'generating))

  ;; A mark ends with the generator however the generator is left. It names the case, so
  ;; that a property inside a generator starts outside one.
  (define (generating? t)
    (eq? (continuation-marks-first (current-continuation-marks) generating #f) t))

  (define (generating-trial who)
    (let ([t (running-trial who)])
      (unless (generating? t)
        (assertion-violation who "a generator is called with draw"))
      t))

  (define (draw-noting who g note!)
    (let ([t (running-trial who)])
      (unless (procedure? g)
        (assertion-violationf who "~s is not a generator" g))
      (let ([x (with-continuation-mark generating t (g))])
        (when (reporting? t) (note! t (value->text x)))
        x)))

  (define (reporting? t)
    (and (trial-writes? t) (not (generating? t))))

  (define (add-line! t line) (trial-lines-set! t (cons line (trial-lines t))))

  (define (draw g)
    (draw-noting 'draw g
      (lambda (t text)
        (trial-draws-set! t (fx+ (trial-draws t) 1))
        (add-line! t (format "draw ~a = ~a" (trial-draws t) text)))))

  (define (draw-binding name g)
    (draw-noting 'check-property g
      (lambda (t text) (add-line! t (format "~s = ~a" name text)))))

  ;; A step's line grows as its arguments are drawn, so that when a generator raises,
  ;; the report has the arguments before it.
  (define (extend-line! t text)
    (let ([lines (trial-lines t)])
      (trial-lines-set! t (cons (string-append (car lines) text) (cdr lines)))))

  (define (open-step t name)
    (when (reporting? t) (add-line! t (format "(~s" name))))
  (define (draw-argument g)
    (draw-noting 'do-steps g (lambda (t text) (extend-line! t (string-append " " text)))))
  (define (close-step t)
    (when (reporting? t) (extend-line! t ")"))))
