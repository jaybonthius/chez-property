(library (property random)
  (export mix seeded-prng
          sample-below sample-integer sample-count sample-steps sample-weighted)
  (import (chezscheme))

  (define mask #xFFFFFFFFFFFFFFFF)

  (define (scramble x)
    (let* ([x (logand (* (logxor x (ash x -30)) #xBF58476D1CE4E5B9) mask)]
           [x (logand (* (logxor x (ash x -27)) #x94D049BB133111EB) mask)])
      (logxor x (ash x -31))))

  ;; Adding a case's number to the seed would make seed 1's second case seed 2's first.
  (define (mix seed n)
    (scramble (logand (+ (scramble (logand (+ seed #x9E3779B97F4A7C15) mask)) n) mask)))

  (define (seeded-prng seed)
    (let ([prng (make-pseudo-random-generator)])
      (pseudo-random-generator-seed! prng (logand seed #xFFFFFFFF))
      prng))

  (define (sample-below prng n) (pseudo-random-generator-next! prng n))

  ;; Uniform values almost never collide or come near zero, so the number of bits is
  ;; uniform instead.
  (define (sample-distance prng most)
    (if (eqv? most 0)
        0
        (let ([x (sample-below prng (ash 1 (sample-below prng (+ (integer-length most) 1))))])
          (if (> x most) (modulo x (+ most 1)) x))))

  (define (sample-integer prng low high simplest)
    (case (sample-below prng 16)
      [(0) low]
      [(1) high]
      [else
       (let ([below (- simplest low)] [above (- high simplest)])
         (if (or (eqv? below 0) (and (not (eqv? above 0)) (fx= 0 (sample-below prng 2))))
             (+ simplest (sample-distance prng above))
             (- simplest (sample-distance prng below))))]))

  ;; Half the counts favour few, and half are uniform, since some faults need many.
  (define (sample-count prng low high)
    (if (fx= 0 (sample-below prng 2))
        (sample-integer prng low high low)
        (fx+ low (sample-below prng (fx+ (fx- high low) 1)))))

  ;; Many steps find faults of state in the fewest steps in all, and few keep a passing
  ;; property fast.
  (define (sample-steps prng most)
    (if (fx= 0 (sample-below prng 4))
        most
        (sample-integer prng 0 most 0)))

  (define (sample-weighted prng weights total)
    (let loop ([x (sample-below prng total)] [i 0])
      (let ([weight (vector-ref weights i)])
        (if (< x weight) i (loop (- x weight) (fx+ i 1)))))))
