(library (property random)
  (export mix seeded-generator
          sample-below sample-integer sample-count sample-weighted)
  (import (chezscheme))

  (define-syntax mask (identifier-syntax #xFFFFFFFFFFFFFFFF))

  (define (scramble x)
    (let* ([x (logand (* (logxor x (ash x -30)) #xBF58476D1CE4E5B9) mask)]
           [x (logand (* (logxor x (ash x -27)) #x94D049BB133111EB) mask)])
      (logxor x (ash x -31))))

  ;; Adding a case's number to the seed would make seed 1's second case seed 2's first.
  (define (mix seed n)
    (scramble (logand (+ (scramble (logand (+ seed #x9E3779B97F4A7C15) mask)) n) mask)))

  (define (seeded-generator seed)
    (let ([g (make-pseudo-random-generator)])
      (pseudo-random-generator-seed! g (logand seed #xFFFFFFFF))
      g))

  (define (sample-below g n) (pseudo-random-generator-next! g n))

  ;; Uniform values almost never collide or come near zero, so the number of bits is
  ;; uniform instead.
  (define (sample-distance g most)
    (if (eqv? most 0)
        0
        (let ([x (sample-below g (ash 1 (sample-below g (+ (integer-length most) 1))))])
          (if (> x most) (modulo x (+ most 1)) x))))

  (define (sample-integer g low high simplest)
    (case (sample-below g 16)
      [(0) low]
      [(1) high]
      [else
       (let ([below (- simplest low)] [above (- high simplest)])
         (if (or (eqv? below 0) (and (not (eqv? above 0)) (fx= 0 (sample-below g 2))))
             (+ simplest (sample-distance g above))
             (- simplest (sample-distance g below))))]))

  ;; Half the counts favour few, and half are uniform, since some faults need many.
  (define (sample-count g low high)
    (if (fx= 0 (sample-below g 2))
        (sample-integer g low high low)
        (fx+ low (sample-below g (fx+ (fx- high low) 1)))))

  (define (sample-weighted g weights total)
    (let loop ([x (sample-below g total)] [i 0])
      (let ([weight (vector-ref weights i)])
        (if (< x weight) i (loop (- x weight) (fx+ i 1)))))))
