(library (property shrink)
  (export shrink)
  (import (chezscheme) (property choices) (property search))

  (define (at-distance c distance)
    (if (< (choice-value c) (choice-simplest c))
        (- (choice-simplest c) distance)
        (+ (choice-simplest c) distance)))

  ;; A shrink can change how many choices there are, so each place is checked against
  ;; the size again. A pass can look at many places between two candidates.
  (define (for-each-choice s f)
    (let loop ([i 0])
      (when (fx< i (size s))
        (check-time! s)
        (f i)
        (loop (fx+ i 1)))))

  (define (for-each-span s f)
    (let loop ([i 0])
      (when (fx< i (vector-length (spans s)))
        (check-time! s)
        (f i (vector-ref (spans s) i))
        (loop (fx+ i 1)))))

  ;; Finds the least distance that works, given one that does, when greater ones work too.
  (define (lower distance works?)
    (unless (or (= distance 0) (works? 0))
      (let halve ([low 0] [high distance])
        (if (<= (- high low) 1)
            ;; Two less often works where one less does not: a value that must stay even.
            (when (> high 2) (works? (- high 2)))
            (let ([middle (quotient (+ low high) 2)])
              (if (works? middle) (halve low middle) (halve middle high)))))))

  ;; f gets a procedure that returns the group as it is after the shrinks so far.
  (define (for-each-group s f)
    (let loop ([i 0])
      (when (fx< i (vector-length (groups s)))
        (check-time! s)
        (f (lambda ()
             (let ([all (groups s)])
               (if (fx< i (vector-length all)) (vector-ref all i) '#()))))
        (loop (fx+ i 1)))))

  (define (cut-elements s)
    (for-each-group s
      (lambda (group)
        (let by ([count (vector-length (group))])
          (when (fx> count 0)
            (let next ([i 0])
              (let* ([g (group)] [n (vector-length g)])
                (when (fx< i n)
                  (let ([last (vector-ref g (fx- (fxmin n (fx+ i count)) 1))])
                    (next
                      (if (try! s (without s (span-start (vector-ref g i)) (span-end last)))
                          i
                          (fx+ i count)))))))
            (by (fxquotient count 2)))))))

  (define (replace-by-inner-spans s)
    (for-each-span s
      (lambda (i p)
        (let next ([p p] [j (fx+ i 1)])
          (when (fx< j (vector-length (spans s)))
            (let ([inner (vector-ref (spans s) j)])
              (when (fx< (span-start inner) (span-end p))
                (if (and (eq? (span-kind p) (span-kind inner))
                         (fx< (fx- (span-end inner) (span-start inner))
                              (fx- (span-end p) (span-start p)))
                         (try! s
                           (replace-range (values-now s) (span-start p) (span-end p)
                             (subvector (values-now s) (span-start inner) (span-end inner)))))
                    (when (fx< i (vector-length (spans s)))
                      (next (vector-ref (spans s) i) (fx+ i 1)))
                    (next p (fx+ j 1))))))))))

  ;; A long list of fixed length would otherwise take a run for each of its numbers.
  (define (simplify-ranges s)
    (let by ([count (fxquotient (size s) 2)])
      (when (fx> count 4)
        (let next ([start 0])
          (when (fx< start (size s))
            (let ([values (values-now s)])
              (do ([i start (fx+ i 1)]) ((fx= i (fxmin (size s) (fx+ start count))))
                (vector-set! values i (choice-simplest (choice-at s i))))
              (try! s values)
              (next (fx+ start count)))))
        (by (fxquotient count 2)))))

  (define (try-at-distance! s i distance)
    (and (fx< i (size s))
         (try-values! s (list (cons i (at-distance (choice-at s i) distance))))))

  (define (try-value! s i x)
    (let ([c (choice-at s i)])
      (when (<= (choice-low c) x (choice-high c))
        (try-values! s (list (cons i x))))))

  (define (lower-each s)
    (for-each-choice s
      (lambda (i)
        (let ([c (choice-at s i)])
          (when (< (choice-value c) (choice-simplest c))
            (try-value! s i (+ (choice-simplest c) (choice-distance c)))))
        (when (fx< i (size s))
          (lower (distance-at s i) (lambda (distance) (try-at-distance! s i distance))))
        (when (fx< i (size s))
          (let* ([c (choice-at s i)] [distance (- (choice-distance c) 1)])
            (when (> distance 0)
              (try-value! s i
                (if (< (choice-value c) (choice-simplest c))
                    (+ (choice-simplest c) distance)
                    (- (choice-simplest c) distance)))))))))

  ;; Lowering a length drops the last elements, and the one that matters may be among
  ;; them. So cut as many choices elsewhere as the lower length leaves unread.
  (define (lower-and-cut s)
    (define (cut-window! values start width)
      (let next ([at start])
        (and (fx< at (vector-length values))
             (let ([at (fxmin at (fx- (vector-length values) width))])
               (or (try! s (replace-range values at (fx+ at width) '#()))
                   (next (fx+ at width)))))))
    (for-each-choice s
      (lambda (i)
        (let by ([amount (distance-at s i)])
          (when (and (> amount 0) (fx< i (size s)))
            (let ([distance (- (distance-at s i) amount)])
              (if (< distance 0)
                  (by (distance-at s i))
                  (let ([values (values-now s)] [shrinks (search-shrinks s)])
                    (vector-set! values i (at-distance (choice-at s i) distance))
                    (let* ([made (try s values)]
                           [unread (if made (fx- (vector-length values) made) 0)])
                      (by
                        (if (or (fx> (search-shrinks s) shrinks)
                                (and (fx> unread 0) (cut-window! values (fx+ i 1) unread)))
                            amount
                            (quotient amount 2))))))))))))

  (define (lower-equal-values s)
    (define (places-like i)
      (let ([c (choice-at s i)])
        (let loop ([j (fx- (size s) 1)] [places '()])
          (if (fx< j i)
              places
              (let ([d (choice-at s j)])
                (loop (fx- j 1)
                  (if (and (= (choice-value d) (choice-value c))
                           (= (choice-simplest d) (choice-simplest c)))
                      (cons j places)
                      places)))))))
    (for-each-choice s
      (lambda (i)
        (when (> (distance-at s i) 0)
          (let ([places (places-like i)])
            (unless (null? (cdr places))
              (let ([last (fold-left fxmax 0 places)])
                (lower (distance-at s i)
                  (lambda (distance)
                    (and (fx< last (size s))
                         (let ([x (at-distance (choice-at s i) distance)])
                           (try-values! s (map (lambda (j) (cons j x)) places)))))))))))))

  ;; The two values keep their difference, or their sum.
  (define (move-pairs s)
    (define (move! i j direction amount)
      (and (fx< j (size s))
           (let* ([a (choice-at s i)] [b (choice-at s j)]
                  [step (if (< (choice-value a) (choice-simplest a)) (- amount) amount)]
                  [y (- (choice-value b) (* direction step))])
             (and (<= amount (choice-distance a))
                  (<= (choice-low b) y (choice-high b))
                  (try-values! s (list (cons i (- (choice-value a) step)) (cons j y)))))))
    (define (move-far! works?)
      (let grow ([amount 1])
        (if (works? amount)
            (grow (* 2 amount))
            (let halve ([amount (quotient amount 2)])
              (when (> amount 0)
                (works? amount)
                (halve (quotient amount 2)))))))
    (for-each-choice s
      (lambda (i)
        (do ([j (fx+ i 1) (fx+ j 1)]) ((fx> j (fx+ i 4)))
          (move-far! (lambda (amount) (move! i j 1 amount)))
          (move-far! (lambda (amount) (move! i j -1 amount)))))))

  (define (sort-siblings s)
    (define (adjacent? group)
      (let loop ([i 1])
        (or (fx>= i (vector-length group))
            (and (fx= (span-end (vector-ref group (fx- i 1))) (span-start (vector-ref group i)))
                 (loop (fx+ i 1))))))
    (define (try-order! first last order)
      (let ([values (values-now s)])
        (try! s
          (replace-range values (span-start first) (span-end last)
            (apply vector-append
              (map (lambda (p) (subvector values (span-start p) (span-end p))) order))))))
    (for-each-group s
      (lambda (group)
        (let* ([g (group)] [n (vector-length g)])
          (when (and (fx> n 1) (adjacent? g))
            (try-order! (vector-ref g 0) (vector-ref g (fx- n 1))
              (vector->list (vector-sort (lambda (p q) (simpler-span? s p q)) g)))
            (let next ([i 1])
              (let ([g (group)])
                (when (fx< i (vector-length g))
                  (check-time! s)
                  (let ([p (vector-ref g (fx- i 1))] [q (vector-ref g i)])
                    (next
                      (if (and (simpler-span? s q p) (try-order! p q (list q p)) (fx> i 1))
                          (fx- i 1)
                          (fx+ i 1))))))))))))

  ;; Moves an alternative to a later place that holds a simpler one, which takes its
  ;; place: a branch of a tree goes where fewer are needed. It goes before its new
  ;; siblings, since a property about order would otherwise see it pass them.
  (define (move-alternatives s)
    (define (first-sibling q)
      (let loop ([i 0])
        (let ([p (vector-ref (spans s) i)])
          (if (and (eq? (span-parent p) (span-parent q)) (eq? (span-kind p) (span-kind q)))
              p
              (loop (fx+ i 1))))))
    (define (move! p q)
      (let* ([values (values-now s)] [at (span-start (first-sibling q))])
        (and (fx>= at (span-end p))
             (try! s
               (vector-append
                 (subvector values 0 (span-start p))
                 (subvector values (span-start q) (span-end q))
                 (subvector values (span-end p) at)
                 (subvector values (span-start p) (span-end p))
                 (subvector values at (span-start q))
                 (subvector values (span-end q) (vector-length values)))))))
    (for-each-span s
      (lambda (i p)
        (when (eq? (span-kind p) 'alternative)
          (let next ([j (fx+ i 1)])
            (when (and (fx< j (vector-length (spans s))) (eq? p (vector-ref (spans s) i)))
              (let ([q (vector-ref (spans s) j)])
                (unless (and (eq? (span-kind q) 'alternative)
                             (fx>= (span-start q) (span-end p))
                             (simpler-span? s q p)
                             (move! p q))
                  (next (fx+ j 1))))))))))

  ;; A window cut across spans joins what they separate, such as the end of one list and
  ;; the start of the next.
  (define (cut-windows s)
    (do ([width 1 (fx+ width 1)]) ((fx> width 5))
      (let next ([i 0])
        (when (fx<= (fx+ i width) (size s))
          (next (if (try! s (without s i (fx+ i width))) i (fx+ i 1)))))))

  (define (cut-neighbours s)
    (for-each-group s
      (lambda (group)
        (do ([count 2 (fx+ count 1)]) ((fx> count 4))
          (let next ([i 0])
            (let ([g (group)])
              (when (fx<= (fx+ i count) (vector-length g))
                (next
                  (if (try! s (without s (span-start (vector-ref g i))
                                (span-end (vector-ref g (fx+ i (fx- count 1))))))
                      i
                      (fx+ i 1))))))))))

  ;; f gets an element's span, and then the span that takes its place for as long as it
  ;; returns true.
  (define (for-each-element s f)
    (for-each-span s
      (lambda (i p)
        (let again ()
          (when (fx< i (vector-length (spans s)))
            (let ([p (vector-ref (spans s) i)])
              (when (and (eq? (span-kind p) 'element) (f p)) (again))))))))

  ;; What the other choices must be can depend on an element. An index has to fall when an
  ;; element before it goes, and the number that is left may have to make up for a number
  ;; that goes.
  (define (cut-element-and-adjust s)
    (define (try-without! p values)
      (try! s (replace-range values (span-start p) (span-end p) '#())))
    (define (lower-one c) (at-distance c (max 0 (- (choice-distance c) 1))))
    (define (numeric? c) (> (- (choice-high c) (choice-low c)) 1))
    (define (adjust-one! p)
      (let next ([i 0])
        (and (fx< i (size s))
             (or (let ([c (choice-at s i)])
                   (and (numeric? c)
                        (not (fx<= (span-start p) i (fx- (span-end p) 1)))
                        (exists
                          (lambda (x)
                            (and (not (= x (choice-value c)))
                                 (let ([values (values-now s)])
                                   (vector-set! values i x)
                                   (try-without! p values))))
                          (list (lower-one c) (choice-low c) (choice-high c)))))
                 (next (fx+ i 1))))))
    (for-each-element s
      (lambda (p)
        (or (try-without! p
              (vector-map (lambda (c) (if (numeric? c) (lower-one c) (choice-value c))) (choices s)))
            (adjust-one! p)))))

  (define (shrink-in-rounds s)
    (let ([shrinks (search-shrinks s)] [size-before (size s)])
      (cut-elements s)
      (replace-by-inner-spans s)
      (simplify-ranges s)
      (lower-each s)
      ;; The rest try far more candidates, so they wait until the size has settled.
      (when (fx= (size s) size-before)
        (lower-and-cut s)
        (lower-equal-values s)
        (move-pairs s)
        (sort-siblings s)
        (move-alternatives s)
        (cut-windows s)
        (cut-neighbours s)
        (cut-element-and-adjust s))
      (when (fx> (search-shrinks s) shrinks) (shrink-in-rounds s))))

  ;; Returns the simplest tape found, the number of runs, and what stopped the search:
  ;; runs, candidates or seconds, or #f when there was nothing left to try.
  (define (shrink first attempt most-runs most-candidates most-seconds)
    (run-search first attempt most-runs most-candidates most-seconds shrink-in-rounds)))
