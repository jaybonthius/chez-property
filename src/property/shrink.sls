(library (property shrink)
  (export shrink)
  (import (chezscheme) (property choices) (property search))

  (define (at-distance c distance)
    (if (< (choice-value c) (choice-simplest c))
        (- (choice-simplest c) distance)
        (+ (choice-simplest c) distance)))

  ;; A shrink can change how many choices there are, so each place is checked against
  ;; the size again.
  (define (for-each-choice s f)
    (let loop ([i 0])
      (when (fx< i (size s))
        (f i)
        (loop (fx+ i 1)))))

  (define (for-each-span s f)
    (let loop ([i 0])
      (when (fx< i (vector-length (spans s)))
        (f i (vector-ref (spans s) i))
        (loop (fx+ i 1)))))

  (define most-items 32)

  ;; Halving finds the least number that fails when every greater one does too. Items have no
  ;; such order, so they are tried from the first, but not all of a long list.
  (define (lower c works?)
    (let* ([distance (choice-distance c)]
           [one-by-one (min distance (if (choice-ordered? c) 1 most-items))])
      (let next ([i 0])
        (if (< i one-by-one)
            (unless (works? i) (next (+ i 1)))
            (let halve ([low (- one-by-one 1)] [high distance])
              (when (> (- high low) 1)
                (let ([middle (quotient (+ low high) 2)])
                  (if (works? middle) (halve low middle) (halve middle high)))))))))

  (define (for-each-group s f)
    (let loop ([i 0])
      (when (fx< i (vector-length (groups s)))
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

  ;; What is wrong with a tree can lie in one of its branches.
  (define (replace-by-inner-spans s)
    (define (first-inner! i)
      (let ([p (vector-ref (spans s) i)])
        (define (replaces? inner)
          (and (eq? (span-kind p) (span-kind inner))
               (fx< (fx- (span-end inner) (span-start inner)) (fx- (span-end p) (span-start p)))
               (try! s
                 (replace-range (values-now s) (span-start p) (span-end p)
                   (subvector (values-now s) (span-start inner) (span-end inner))))))
        (let next ([j (fx+ i 1)])
          (and (fx< j (vector-length (spans s)))
               (let ([inner (vector-ref (spans s) j)])
                 (and (fx< (span-start inner) (span-end p))
                      (or (replaces? inner) (next (fx+ j 1)))))))))
    (for-each-span s
      (lambda (i p)
        (let again ()
          (when (and (fx< i (vector-length (spans s))) (first-inner! i)) (again))))))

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
          (lower (choice-at s i) (lambda (distance) (try-at-distance! s i distance))))
        (when (fx< i (size s))
          (let* ([c (choice-at s i)] [distance (- (choice-distance c) 1)])
            (when (> distance 0)
              (try-value! s i
                (if (< (choice-value c) (choice-simplest c))
                    (+ (choice-simplest c) distance)
                    (- (choice-simplest c) distance)))))))))

  ;; When a key is used where it was stored, both must stay equal however far apart.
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
                (lower (choice-at s i)
                  (lambda (distance)
                    (and (fx< last (size s))
                         (let ([x (at-distance (choice-at s i) distance)])
                           (try-values! s (map (lambda (j) (cons j x)) places)))))))))))))

  ;; When x + y must reach 1000, or x and y must be one apart, lowering either alone passes.
  (define (move-pairs s)
    (define (move! i j direction amount)
      (and (fx< j (size s))
           (let* ([a (choice-at s i)] [b (choice-at s j)]
                  [step (if (< (choice-value a) (choice-simplest a)) (- amount) amount)]
                  [y (- (choice-value b) (* direction step))])
             (and (choice-ordered? a) (choice-ordered? b) (<= amount (choice-distance a))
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
        (do ([j (fx+ i 1) (fx+ j 1)]) ((fx> j (fx+ i 12)))
          (move-far! (lambda (amount) (move! i j 1 amount)))
          (move-far! (lambda (amount) (move! i j -1 amount)))))))

  ;; A tree can need fewer branches when one of them hangs elsewhere, so an alternative
  ;; changes places with a simpler one further on. It goes before its new siblings, since a
  ;; property about order would otherwise see it pass them.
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
    (do ([width 1 (fx+ width 1)]) ((fx> width 2))
      (let next ([i 0])
        (when (fx<= (fx+ i width) (size s))
          (next (if (try! s (without s i (fx+ i width))) i (fx+ i 1)))))))

  ;; Two steps can cancel each other, such as an insert and its undo, so that neither can
  ;; go alone.
  (define (cut-neighbours s)
    (for-each-group s
      (lambda (group)
        (let next ([i 1])
          (let ([g (group)])
            (when (fx< i (vector-length g))
              (next
                (if (try! s (without s (span-start (vector-ref g (fx- i 1)))
                              (span-end (vector-ref g i))))
                    i
                    (fx+ i 1)))))))))

  ;; What the other choices must be can depend on an element. An index has to fall when an
  ;; element before it goes, and the number that is left may have to make up for a number
  ;; that goes.
  (define (cut-element-and-adjust s)
    (define (try-without! p values)
      (try! s (replace-range values (span-start p) (span-end p) '#())))
    (define (lower-one c) (at-distance c (max 0 (- (choice-distance c) 1))))
    (define (numeric? c) (and (choice-ordered? c) (> (- (choice-high c) (choice-low c)) 1)))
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
    (define (adjust-all! p)
      (try-without! p
        (vector-map (lambda (c) (if (numeric? c) (lower-one c) (choice-value c))) (choices s))))
    (for-each-span s
      (lambda (i p)
        ;; Once p is cut, the element after it has its place.
        (let again ([p p])
          (when (and (eq? (span-kind p) 'element)
                     (or (adjust-all! p) (adjust-one! p))
                     (fx< i (vector-length (spans s))))
            (again (vector-ref (spans s) i)))))))

  (define (shrink-in-rounds s)
    (let ([shrinks (search-shrinks s)] [size-before (size s)])
      (cut-elements s)
      (replace-by-inner-spans s)
      (lower-each s)
      ;; The rest try far more candidates, so they wait until the size has settled.
      (when (fx= (size s) size-before)
        (lower-equal-values s)
        (move-pairs s)
        (move-alternatives s)
        (cut-windows s)
        (cut-neighbours s)
        (cut-element-and-adjust s))
      (when (fx> (search-shrinks s) shrinks) (shrink-in-rounds s))))

  (define (shrink first attempt most-runs most-candidates most-seconds)
    (run-search first attempt most-runs most-candidates most-seconds shrink-in-rounds)))
