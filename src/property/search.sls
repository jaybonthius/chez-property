(library (property search)
  (export run-search search-shrinks check-time!
          choices spans groups size choice-at distance-at values-now simpler-span?
          try try! try-values! subvector replace-range without)
  (import (chezscheme) (property choices))

  ;; attempt runs the property on a vector of values, given with the most choices it may
  ;; make. It returns whether the same failure came and the tape of the choices made,
  ;; which is #f when there were more.
  (define-record-type search
    (sealed #t)
    (fields attempt most-runs most-candidates deadline stop seen
            (mutable best) (mutable groups)
            (mutable runs) (mutable candidates) (mutable shrinks)))

  ;; Shorter is simpler, and then lower. As each step taken is simpler than the last,
  ;; no search can go round in a circle.
  (define (compare-choices a b)
    (let ([da (choice-distance a)] [db (choice-distance b)])
      (cond
        [(< da db) -1]
        [(> da db) 1]
        [(= (choice-value a) (choice-value b)) 0]
        [(> (choice-value a) (choice-simplest a)) -1]
        [else 1])))

  (define (compare-ranges a a-start a-end b b-start b-end)
    (let ([a-size (fx- a-end a-start)] [b-size (fx- b-end b-start)])
      (cond
        [(fx< a-size b-size) -1]
        [(fx> a-size b-size) 1]
        [else
         (let loop ([i 0])
           (if (fx= i a-size)
               0
               (let ([order (compare-choices (vector-ref a (fx+ a-start i))
                              (vector-ref b (fx+ b-start i)))])
                 (if (fx= order 0) (loop (fx+ i 1)) order))))])))

  (define (simpler? a b)
    (fx< (compare-ranges a 0 (vector-length a) b 0 (vector-length b)) 0))

  (define (choices s) (tape-choices (search-best s)))
  (define (spans s) (tape-spans (search-best s)))
  (define (size s) (vector-length (choices s)))
  (define (choice-at s i) (vector-ref (choices s) i))
  (define (distance-at s i) (choice-distance (choice-at s i)))
  (define (values-now s) (vector-map choice-value (choices s)))

  (define (now) (current-time 'time-monotonic))

  (define (check-time! s)
    (when (time>? (now) (search-deadline s)) ((search-stop s) 'seconds)))

  ;; Keeping the inputs themselves would take gigabytes for a large value. When two
  ;; inputs hash alike, one candidate is missed.
  (define (hash-values values)
    (let ([n (vector-length values)])
      (let loop ([i 0] [h n])
        (if (fx= i n)
            h
            (loop (fx+ i 1)
              (fx+/wraparound (fx*/wraparound h #x5851F42D4C957F3)
                (let ([x (vector-ref values i)]) (if (fixnum? x) x (equal-hash x)))))))))

  ;; Returns the number of choices the property made, or #f when it made too many.
  ;; Repeats count as candidates, since a pass that only repeats itself never ends.
  (define (try s values)
    (when (fx= (search-candidates s) (search-most-candidates s)) ((search-stop s) 'candidates))
    (search-candidates-set! s (fx+ (search-candidates s) 1))
    (check-time! s)
    (let* ([hash (hash-values values)] [seen (hashtable-ref (search-seen s) hash 'new)])
      (if (eq? seen 'new)
          (begin
            (when (fx= (search-runs s) (search-most-runs s)) ((search-stop s) 'runs))
            (search-runs-set! s (fx+ (search-runs s) 1))
            (let-values ([(same? tape) ((search-attempt s) values (size s))])
              (let ([made (and tape (vector-length (tape-choices tape)))])
                (hashtable-set! (search-seen s) hash made)
                (when (and same? (simpler? (tape-choices tape) (choices s)))
                  (search-best-set! s tape)
                  (search-groups-set! s #f)
                  (search-shrinks-set! s (fx+ (search-shrinks s) 1)))
                made)))
          seen)))

  (define (try! s values)
    (let ([shrinks (search-shrinks s)])
      (try s values)
      (fx> (search-shrinks s) shrinks)))

  (define (subvector v start end)
    (let ([out (make-vector (fx- end start))])
      (do ([i start (fx+ i 1)]) ((fx= i end) out)
        (vector-set! out (fx- i start) (vector-ref v i)))))

  (define (replace-range values start end middle)
    (vector-append (subvector values 0 start) middle
      (subvector values end (vector-length values))))

  (define (without s start end) (replace-range (values-now s) start end '#()))

  (define (try-values! s changes)
    (let ([values (values-now s)])
      (for-each (lambda (change) (vector-set! values (car change) (cdr change))) changes)
      (try! s values)))

  (define (simpler-span? s p q)
    (fx< (compare-ranges (choices s) (span-start p) (span-end p)
           (choices s) (span-start q) (span-end q))
         0))

  ;; Spans of one kind that follow each other inside one parent, such as the elements of
  ;; one list.
  (define (find-groups spans)
    (let ([by-parent (make-eq-hashtable)] [parents '()])
      (vector-for-each
        (lambda (p)
          (let* ([cell (eq-hashtable-cell by-parent (span-parent p) '())] [groups (cdr cell)])
            (when (null? groups) (set! parents (cons (span-parent p) parents)))
            (set-cdr! cell
              (if (and (pair? groups) (eq? (span-kind (caar groups)) (span-kind p)))
                  (cons (cons p (car groups)) (cdr groups))
                  (cons (list p) groups)))))
        spans)
      (list->vector
        (fold-left
          (lambda (out parent)
            (fold-left (lambda (out group) (cons (list->vector (reverse group)) out))
              out (hashtable-ref by-parent parent '())))
          '() parents))))

  (define (groups s)
    (or (search-groups s)
        (let ([groups (find-groups (spans s))])
          (search-groups-set! s groups)
          groups)))

  (define (run-search first attempt most-runs most-candidates most-seconds search!)
    (let* ([deadline (add-duration (now) (make-time 'time-duration 0 most-seconds))]
           [s #f]
           [stopped-by
            (call/cc
              (lambda (stop)
                (set! s
                  (make-search attempt most-runs most-candidates deadline stop
                    (make-eqv-hashtable) first #f 0 0 0))
                (hashtable-set! (search-seen s) (hash-values (values-now s)) (size s))
                (search! s)
                #f))])
      (values (search-best s) (search-runs s) stopped-by))))
