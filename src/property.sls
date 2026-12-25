(library (property)
  (export check-property do-steps where always
          draw assume after-case

          integer-in boolean char-in char string-of list-of
          constant element-of one-of weighted tuple mapped such-that

          property-cases property-seed)
  (import (chezscheme) (test)
          (property trials) (property generators) (property runs) (property steps))

  (meta define (form-position x)
    (let ([a (syntax->annotation x)])
      (and a
           (call-with-values
             (lambda () (locate-source-object-source (annotation-source a) #t #t))
             (case-lambda
               [(path line column) (list path line column)]
               [other #f])))))

  (define-syntax check-property
    (lambda (x)
      (syntax-case x ()
        [(k ([name generator] ...) body1 body2 ...)
         (for-all identifier? #'(name ...))
         (with-syntax ([position (datum->syntax #'k (form-position x))])
           #'(run-property 'position
               (lambda ()
                 (let* ([name (draw-binding 'name generator)] ...)
                   body1 body2 ...))))]
        [_ (syntax-violation 'check-property
             "expected (check-property ([name generator] ...) body1 body2 ...)" x)])))

  (define-syntax where
    (lambda (x)
      (syntax-violation 'where "expected only after the name in a step of do-steps" x)))

  (define-syntax always
    (lambda (x)
      (syntax-violation 'always "expected only in the last clause of do-steps" x)))

  (define (check-always position thunk)
    (call-with-values thunk
      (case-lambda
        [(x)
         (unless x
           (report-failure! position (lambda (p) (display "  always returned #f\n" p))))]
        [results (void)])))

  (define-syntax do-steps
    (lambda (x)
      (define (step clause)
        (syntax-case clause (where)
          [((name [argument generator] ...) (where test) body1 body2 ...)
           (for-all identifier? #'(name argument ...))
           #'(make-step
               (lambda () test)
               (lambda (t)
                 (open-step t 'name)
                 (let* ([argument (draw-argument generator)] ...)
                   (close-step t)
                   (let () body1 body2 ...))))]
          [((name [argument generator] ...) body1 body2 ...)
           (for-all identifier? #'(name argument ...))
           (step #'((name [argument generator] ...) (where #t) body1 body2 ...))]
          [_ (syntax-violation 'do-steps
               "expected [(name [argument generator] ...) (where test) body1 body2 ...]"
               x clause)]))
      (syntax-case x (always)
        [(k most clause1 clause2 ... [always body1 body2 ...])
         (with-syntax ([(step1 ...) (map step #'(clause1 clause2 ...))]
                       [position
                        (syntax-case x ()
                          [(_ ... last) (datum->syntax #'k (form-position #'last))])])
           #'(run-steps most (list step1 ...)
               (lambda () (check-always 'position (lambda () body1 body2 ...)))))]
        [(k most clause1 clause2 ...)
         (with-syntax ([(step1 ...) (map step #'(clause1 clause2 ...))])
           #'(run-steps most (list step1 ...) void))]
        [_ (syntax-violation 'do-steps "expected (do-steps most clause1 clause2 ...)" x)]))))
