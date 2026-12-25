(library (property steps)
  (export make-step run-steps)
  (import (chezscheme) (property random) (property choices) (property cases))

  (define-record-type step
    (sealed #t)
    (fields allowed? run))

  ;; The choice is of a place among all the steps, not among those allowed, so that it
  ;; still names the same step when an earlier one is cut and others become allowed.
  (define (choose-step c steps)
    (let ([allowed (let loop ([steps steps] [i 0])
                     (cond
                       [(null? steps) '()]
                       [((step-allowed? (car steps))) (cons i (loop (cdr steps) (fx+ i 1)))]
                       [else (loop (cdr steps) (fx+ i 1))]))])
      (when (null? allowed) (assertion-violation 'do-steps "no step is allowed"))
      (let ([i (choose c 0 (fx- (length steps) 1) 0
                 (g) (list-ref allowed (sample-below g (length allowed))))])
        (list-ref steps (or (find (lambda (a) (fx>= a i)) allowed) (car allowed))))))

  (define (run-steps most steps always)
    (unless (and (fixnum? most) (fx> most 0))
      (assertion-violationf 'do-steps "~s is not a number of steps" most))
    (let* ([c (running-case 'do-steps)]
           [prng (source-prng c)]
           [n (and prng (sample-count prng 0 most))])
      (with-span c 'steps
        (let loop ([i 0])
          (always)
          (when (with-span c 'element
                  (and (another? c i 0 (if (case-failure c) i most) n)
                       (begin ((step-run (choose-step c steps)) c) #t)))
            (loop (fx+ i 1))))))))
