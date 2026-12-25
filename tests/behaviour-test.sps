(import (chezscheme) (test) (property))

(include "tests/reported.ss")

(define small (integer-in 0 1000))

;; What check-property reports as the smallest x that breaks the rule, for ten seeds.
(define-syntax smallest
  (syntax-rules ()
    [(_ generator rule)
     (map (lambda (seed)
            (parameterize ([property-seed seed] [property-cases 10000])
              (reported-value 'x
                (report-of (lambda () (check-property ([x generator]) (rule x)))))))
          '(1 2 3 4 5 6 7 8 9 10))]))
(define (ten x) (make-list 10 x))

(define (cases-of seed cases)
  (let ([xs '()])
    (parameterize ([property-seed seed] [property-cases cases])
      (check-property ([x small] [s (string-of char 0 5)]) (set! xs (cons (cons x s) xs))))
    (reverse xs)))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? (substring text i (+ i n)) part) (loop (+ i 1)))))))

(test "1: a false property fails with a counterexample, and a true one is silent"
  (check-equal? #f (report-of (lambda () (check-property ([x small]) (check (>= x 0))))))
  (check-equal? 10 (reported-value 'x
                     (report-of (lambda () (check-property ([x small]) (check (< x 10))))))))

(test "2: the same seed gives the same cases and the same report"
  (check-equal? (cases-of 1 100) (cases-of 1 100))
  (check (not (equal? (cases-of 1 100) (cases-of 2 100))))
  (let ([failing (lambda () (check-property ([x small]) (check (< x 100))))])
    (check-equal? (report-of failing) (report-of failing))))

(test "2: a longer run begins with the cases of a shorter one"
  (check-equal? (cases-of 1 100) (list-head (cases-of 1 300) 100)))

(test "neither random nor its seed changes the cases, nor do they change it"
  (define (next-randoms) (map (lambda (i) (random 1000000)) (iota 5)))
  (define alone (begin (random-seed 5) (next-randoms)))
  (random-seed 5)
  (check-property ([x small]) (>= x 0))
  (check-equal? alone (next-randoms))
  (let ([xs '()])
    (check-property ([x small] [s (string-of char 0 5)])
      (random-seed 9)
      (random 10)
      (set! xs (cons (cons x s) xs)))
    (check-equal? (cases-of 1 100) (reverse xs))))

(test "100 cases run by default, with the simplest first"
  (check-equal? 100 (property-cases))
  (check-equal? 1 (property-seed))
  (check-equal? 100 (length (cases-of (property-seed) (property-cases))))
  (check-equal? '(0 . "") (car (cases-of 12345 1))))

(test "5: a failure that does not repeat is said not to, and is not shrunk"
  (define runs 0)
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (set! runs (+ runs 1))
          (check (not (= runs 7)))))))
  (check (contains? report "the failure does not always repeat; a second run drew:"))
  (check-equal? 8 runs))

(test "5: a failure that stops repeating while it is shrunk is said to"
  (define failures 0)
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (when (> x 10)
            (set! failures (+ failures 1))
            (check (> failures 4)))))))
  (check (contains? report "the failure does not always repeat; a second run drew:")))

(test "6: a raise is a failure, and its message is in the report"
  (define report
    (report-of (lambda () (check-property ([x small]) (when (> x 5) (error 'probe "too big" x))))))
  (check-equal? 6 (reported-value 'x report))
  (check (contains? report "raised: Exception in probe: too big with irritant 6")))

(test "7: an integer shrinks to 0, or to the bound nearest to it"
  (check-equal? (ten 0) (smallest (integer-in -1000 1000) (lambda (x) #f)))
  (check-equal? (ten 101) (smallest (integer-in 101 5000) (lambda (x) #f)))
  (check-equal? (ten -7) (smallest (integer-in -5000 -7) (lambda (x) #f))))

(test "8: a failure above a threshold shrinks to the threshold"
  (check-equal? (ten 777) (smallest (integer-in -100000 100000) (lambda (x) (< x 777))))
  (check-equal? (ten -778) (smallest (integer-in -100000 0) (lambda (x) (> x -778))))
  (check-equal? (ten 100)
    (smallest (integer-in 0 100000) (lambda (x) (or (odd? x) (< x 100)))))
  (check-equal? (ten (expt 10 25))
    (smallest (integer-in 0 (expt 10 30)) (lambda (x) (< x (expt 10 25))))))

(test "9: a list that must have five elements shrinks to five of the simplest"
  (check-equal? (ten '(0 0 0 0 0)) (smallest (list-of small 0 20) (lambda (x) (< (length x) 5))))
  (check-equal? (ten '(50)) (smallest (list-of small 0 20) (lambda (x) (for-all (lambda (n) (< n 50)) x)))))

(test "10: a string shrinks to the simplest that still fails"
  (check-equal? (ten "") (smallest (string-of char 0 20) (lambda (x) #f)))
  (check-equal? (ten "aaa") (smallest (string-of char 0 20) (lambda (x) (< (string-length x) 3))))
  (check-equal? (ten "A")
    (smallest (string-of char 0 20) (lambda (x) (string=? x (string-downcase x))))))

(test "11: a choice shrinks towards its first alternative"
  (check-equal? (ten 'a) (smallest (one-of (constant 'a) (constant 'b)) (lambda (x) #f)))
  (check-equal? (ten 'b)
    (smallest (element-of '(a b c d)) (lambda (x) (eq? x 'a))))
  (check-equal? (ten #f) (smallest boolean (lambda (x) #f)))
  (check-equal? (ten 'b)
    (smallest (weighted (cons 1 (constant 'a)) (cons 5 (constant 'b)) (cons 9 (constant 'c)))
      (lambda (x) (eq? x 'a)))))

(test "12: an alternative of weight 0 is never drawn, nor while shrinking"
  (define zero-drawn? #f)
  (define zero (lambda () (set! zero-drawn? #t) 0))
  (check-equal? (ten '(500 500))
    (smallest (list-of (weighted (cons 0 zero) (cons 1 (integer-in 500 900)) (cons 0 zero)) 0 10)
      (lambda (x) (< (length x) 2))))
  (check (not zero-drawn?)))

(test "13: bounds, filters and assumptions hold for every value, while shrinking too"
  (define (even-list? xs) (for-all even? xs))
  (define runs 0)
  (define wrong '())
  (report-of
    (lambda ()
      (check-property ([low (integer-in -50 50)]
                       [high (integer-in low (+ low 9))]
                       [xs (such-that even-list? (list-of (integer-in low high) 2 6))]
                       [c (char-in #\d #\k)])
        (assume (not (= low 3)))
        (set! runs (+ runs 1))
        (unless (and (<= -50 low high (+ low 9) 59) (<= 2 (length xs) 6) (even-list? xs)
                     (for-all (lambda (x) (<= low x high)) xs) (char<=? #\d c #\k)
                     (not (= low 3)))
          (set! wrong (cons (list low high xs c) wrong)))
        (check (< (fold-left + 0 xs) 40)))))
  (check (> runs 50))
  (check-equal? '() wrong))

(test "14: a length and a list of that length shrink together"
  (check-equal? (ten '(2 (0 1)))
    (smallest
      (lambda () (let* ([n (draw (integer-in 0 50))] [xs (draw (list-of small n n))]) (list n xs)))
      (lambda (x) (equal? (cadr x) (list-sort >= (cadr x)))))))

(test "15: two related values shrink together"
  (check-equal? (ten '(0 1))
    (smallest (list-of small 2 2) (lambda (x) (>= (car x) (cadr x)))))
  (check-equal? (ten 1000)
    (map (lambda (x) (+ (car x) (cadr x)))
         (smallest (list-of small 2 2) (lambda (x) (< (+ (car x) (cadr x)) 1000))))))

(test "15: two equal values far apart shrink together"
  (check-equal? (ten '(11 (0 0 0 0 0 0 0 0) 11))
    (smallest
      (lambda ()
        (let* ([a (draw small)] [xs (draw (list-of small 8 8))] [b (draw small)]) (list a xs b)))
      (lambda (x) (not (and (= (car x) (caddr x)) (> (car x) 10)))))))

(test "16: recursive data ends and shrinks to its simplest"
  (define (tree depth)
    (lambda ()
      (draw (weighted (cons 1 (integer-in 0 99))
                      (cons (if (= depth 0) 0 3) (list-of (tree (- depth 1)) 0 4))))))
  (define (depth-of x) (if (pair? x) (+ 1 (apply max (map depth-of x))) 0))
  (check-equal? (ten 0) (smallest (tree 5) (lambda (x) #f)))
  (check-equal? (ten '(((0)))) (smallest (tree 5) (lambda (x) (< (depth-of x) 3))))
  (check-equal? (ten 77)
    (smallest (tree 5)
      (lambda (x) (let without-77? ([x x]) (if (list? x) (for-all without-77? x) (not (= x 77))))))))

(define seeds (map add1 (iota 20)))
(define (distinct xs)
  (list-sort < (fold-left (lambda (out x) (if (memv x out) out (cons x out))) '() xs)))
(define (smallest-by-seed body)
  (map (lambda (seed)
         (parameterize ([property-seed seed] [property-cases 1000])
           (reported-value 'x (report-of (lambda () (check-property ([x small]) (body x) #t))))))
       seeds))

(test "19: shrinking does not slide from one failing check to another"
  (check-equal? '(1 500)
    (distinct
      (smallest-by-seed
        (lambda (x)
          (when (>= x 500) (check (not 'large)))
          (when (<= 1 x 499) (check (not 'small))))))))

(test "19: a raise is told from another by its place, or by its message when that is fixed"
  (define (fail message x) (error 'f message x) #f)
  (check-equal? '(1 500)
    (distinct
      (smallest-by-seed
        (lambda (x) (cond [(>= x 500) (fail "large" x)] [(>= x 1) (fail "small" x)])))))
  (check-equal? '(1 500)
    (distinct
      (smallest-by-seed
        (lambda (x)
          (cond
            [(>= x 500) (error 'f "too large") #f]
            [(>= x 1) (error 'f "too large") #f])))))
  (check-equal? '(7)
    (distinct
      (smallest-by-seed
        (lambda (x) (when (>= x 7) (error 'f (format "~a is too large" x)) #f))))))

(test "19: a skipped candidate is not a failure"
  (check-equal? (ten 8)
    (smallest small (lambda (x) (assume (or (= x 0) (> x 7))) (= x 0)))))

(test "19: a candidate that is stopped for drawing more than before is not a failure"
  (check-equal? (ten 100)
    (smallest small
      (lambda (x)
        (check (< x 5))
        (draw (let ([n (if (< x 100) 50 0)]) (list-of small n n)))
        #t))))

(test "20: skipped cases do not count"
  (define ran 0)
  (check-property ([x small])
    (assume (even? x))
    (set! ran (+ ran 1)))
  (check-equal? 100 ran))

(test "20: a property that skips ten times its cases fails with both counts"
  (define report
    (report-of
      (lambda ()
        (parameterize ([property-cases 20])
          (check-property ([x small]) (assume (= x 777)))))))
  (check (contains? report "of 20 cases ran and 200 were skipped; CHECK_SEED=1 does so again"))
  (check (contains? (report-of (lambda () (check-property ([x (such-that negative? small)]) #t)))
           "0 of 100 cases ran and 1000 were skipped")))

(test "21: steps shrink to the fewest that fail"
  (define (steps seed)
    (parameterize ([property-seed seed] [property-cases 1000])
      (reported-lines
        (report-of
          (lambda ()
            (check-property ()
              (let ([count 0] [expected 0])
                (do-steps 30
                  [(up) (set! count (+ count 1)) (set! expected (+ expected 1))]
                  [(down)
                   (where (> expected 0))
                   (set! count (if (= count 4) 2 (- count 1)))
                   (set! expected (- expected 1))]
                  [(ignored [x small]) (void)]
                  [always (check-equal? expected count)]))))))))
  (for-each
    (lambda (seed) (check-equal? '("(up)" "(up)" "(up)" "(up)" "(down)") (steps seed)))
    seeds))

(test "22: a step that is not allowed does not run, and with none allowed it is an error"
  (define ran '())
  (check-property ()
    (do-steps 10
      [(never) (where #f) (set! ran (cons 'never ran))]
      [(sometimes) (set! ran (cons 'sometimes ran))]))
  (check (memq 'sometimes ran))
  (check (not (memq 'never ran)))
  (check (contains?
           (report-of (lambda () (check-property () (do-steps 10 [(never) (where #f) (void)]))))
           "Exception in do-steps: no step is allowed")))

(test "22: where is tested before the arguments are drawn"
  (check-property ()
    (let ([items '()])
      (do-steps 20
        [(push [x small]) (set! items (cons x items))]
        [(pick [x (element-of items)]) (where (pair? items)) (check (memv x items))]))))

(test "always runs before the first step and after each"
  (check-property ()
    (let ([log '()])
      (do-steps 10
        [(step) (set! log (cons 'step log))]
        [always (set! log (cons 'always log))])
      (check-equal? 'always (car log))
      (check (let loop ([log log])
               (or (null? (cdr log))
                   (and (not (eq? (car log) (cadr log))) (loop (cdr log))))))
      (check (odd? (length log))))))

(test "steps stop after a failed check"
  (define after-failure 0)
  (report-of
    (lambda ()
      (check-property ()
        (let ([failed? #f])
          (do-steps 20
            [(step [x small])
             (when failed? (set! after-failure (+ after-failure 1)))
             (unless (< x 500) (set! failed? #t))
             (check (< x 500))])))))
  (check-equal? 0 after-failure))

(test "23: cleanup runs once after every case, however it ended, the newest first"
  (define open 0)
  (define most-open 0)
  (define order '())
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (set! open (+ open 1))
          (set! most-open (max most-open open))
          (set! order '())
          (after-case (lambda () (set! open (- open 1)) (set! order (cons 'first order))))
          (after-case (lambda () (set! order (cons 'second order))))
          (assume (not (= x 3)))
          (check (< x 20))
          (when (> x 700) (error 'f "raised"))
          (draw boolean)))))
  (check report)
  (check-equal? 0 open)
  (check-equal? 1 most-open)
  (check-equal? '(first second) order))

(test "23: a raise in cleanup fails the case, and the other cleanups run"
  (define cases 0)
  (define ran 0)
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (set! cases (+ cases 1))
          (after-case (lambda () (set! ran (+ ran 1))))
          (after-case (lambda () (when (> x 9) (error 'clean "left over"))))))))
  (check-equal? 10 (reported-value 'x report))
  (check (contains? report "Exception in clean: left over"))
  (check-equal? cases ran))

(test "the first failure counts, and the body goes on after it"
  (define reached? #f)
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (check (not 'first))
          (set! reached? #t)
          (error 'f "second")))))
  (check reached?)
  (check (contains? report "(not 'first) is false"))
  (check (not (contains? report "second"))))

(test "a body that returns #f fails, and one that returns nothing or several values does not"
  (check (contains? (report-of (lambda () (check-property ([x small]) (< x 10))))
           "the body returned #f"))
  (check-property () (values))
  (check-property () (values #f #f)))

(test "always fails when it returns #f"
  (define report
    (report-of
      (lambda ()
        (check-property ()
          (let ([n 0]) (do-steps 9 [(add) (set! n (+ n 1))] [always (< n 3)]))))))
  (check-equal? '("(add)" "(add)" "(add)") (reported-lines report))
  (check (contains? report "always returned #f")))

(test "values are written as they were drawn, not as the body left them"
  (define report
    (report-of
      (lambda ()
        (check-property ([v (mapped list->vector (list-of small 2 6))])
          (let ([sorted? (equal? (vector->list v) (list-sort < (vector->list v)))])
            (vector-fill! v 'changed)
            sorted?)))))
  (check-equal? '#(1 0) (reported-value 'v report)))

(test "draws in the body are listed, and draws inside a generator are not"
  (define (report-with-draws)
    (check-property ([x (lambda () (+ (draw small) (draw small)))])
      (draw boolean)
      (do-steps 5 [(step [y (lambda () (draw (constant 'y)))]) (draw (constant 'z))])
      #f))
  (check-equal? '("x = 0" "draw 1 = #f") (reported-lines (report-of report-with-draws))))
