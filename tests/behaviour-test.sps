(import (chezscheme) (test) (property))

(include "tests/reported.ss")

(define small (integer-in 0 1000))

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
  (check-equal? '(0 . "") (car (cases-of 12345 1)))
  (for-each
    (lambda (range simplest)
      (parameterize ([property-cases 1])
        (check-property ([x (integer-in (car range) (cdr range))]) (check-equal? simplest x))))
    '((-1000 . 1000) (-9 . -5) (5 . 9)) '(0 -5 5)))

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

(test "5: a second run that fails in another way is not a repeat"
  (define runs 0)
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (set! runs (+ runs 1))
          (check (not (= runs 7)))
          (check (not (= runs 8)))))))
  (check (contains? report "the failure does not always repeat; a second run drew:"))
  (check (contains? report "(not (= runs 7)) is false"))
  (check-equal? 8 runs))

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

(test "11: an item shrinks to the first that fails, whatever its place among those that do not"
  (define letters (map (lambda (i) (integer->char (+ i 97))) (iota 17)))
  (define (b-or-q? x) (memv x '(#\b #\q)))
  (define (holds? x) (not (b-or-q? x)))
  (check-equal? (ten #\b) (smallest (element-of letters) holds?))
  (check-equal? (ten #\b) (smallest (apply one-of (map constant letters)) holds?))
  (check-equal? (ten #\b)
    (smallest (apply weighted (map (lambda (c) (cons 1 (constant c))) letters)) holds?))
  (check-equal? (ten '(#\b #\b))
    (smallest (list-of (element-of letters) 0 20) (lambda (x) (< (length (filter b-or-q? x)) 2)))))

(test "11: the first 32 items of a long list are tried one by one, and the rest by halves"
  (define runs 0)
  (define (counted holds?) (lambda (x) (set! runs (+ runs 1)) (holds? x)))
  (check-equal? (ten 31)
    (smallest (element-of (iota 5000)) (lambda (x) (not (or (= x 31) (> x 4000))))))
  (check-equal? (ten 700) (smallest (element-of (iota 5000)) (lambda (x) (< x 700))))
  (parameterize ([property-cases 1000])
    (report-of
      (lambda ()
        (check-property ([x (element-of (iota 5000))]) ((counted (lambda (x) (< x 700))) x)))))
  (check-compare > 120 runs))

(test "11: an item is not moved as a number is, which would take twice the runs"
  (define runs 0)
  (parameterize ([property-cases 100000])
    (check-equal? '(47 48 49)
      (list-sort <
        (reported-value 'x
          (report-of
            (lambda ()
              (check-property ([x (list-of (element-of (iota 50)) 0 40)])
                (when (> runs 0) (set! runs (+ runs 1)))
                (if (for-all (lambda (item) (memv item x)) '(47 48 49))
                    (begin (set! runs (max runs 1)) #f)
                    #t))))))))
  (check-compare > 200 runs))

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
  (let ()
    (define (tree-of-pairs depth)
      (if (= depth 0)
          small
          (one-of small
            (lambda ()
              (let* ([a (draw (tree-of-pairs (- depth 1)))] [b (draw (tree-of-pairs (- depth 1)))])
                (cons a b))))))
    (check-equal? (ten '(1 . 1))
      (smallest (tree-of-pairs 6)
        (lambda (x)
          (let ([leaves (let loop ([x x] [out '()])
                          (if (pair? x) (loop (car x) (loop (cdr x) out)) (cons x out)))])
            (let distinct? ([xs (remv 0 leaves)])
              (or (null? xs) (and (not (memv (car xs) (cdr xs))) (distinct? (cdr xs))))))))))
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

(test "19: raises from one place are told apart by each part that does not hold the value"
  (define (raise-one large small)
    (lambda (x) (when (>= x 1) (raise (if (>= x 500) (large x) (small x))) #f)))
  (define (condition-of make-type who)
    (lambda (x)
      (condition (make-type) (make-who-condition who) (make-message-condition "too large")
        (make-irritants-condition (list x)))))
  (define (formatted text)
    (lambda (x)
      (condition (make-error) (make-format-condition) (make-message-condition text)
        (make-irritants-condition '()))))
  (define (found large small) (distinct (smallest-by-seed (raise-one large small))))
  (check-equal? '(1 500) (found (condition-of make-error 'f) (condition-of make-assertion-violation 'f)))
  (check-equal? '(1 500) (found (condition-of make-error 'f) (condition-of make-error 'g)))
  (check-equal? '(1 500) (found (formatted "too large") (formatted "too small")))
  (check-equal? '(1 500) (found (lambda (x) 'large) (lambda (x) 'small)))
  (check-equal? '(1) (found (condition-of make-error 'f) (condition-of make-error 'f)))
  (check-equal? '(1)
    (found (lambda (x) (format "~a is large" x)) (lambda (x) (format "~a is small" x)))))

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

(test "22: each allowed step runs as often as any other, whatever their places"
  (define counts (make-eq-hashtable))
  (define (count! name) (hashtable-update! counts name add1 0))
  (parameterize ([property-cases 1000])
    (check-property ()
      (do-steps 20
        [(never) (where #f) (void)]
        [(first) (count! 'first)]
        [(nor-this) (where #f) (void)]
        [(second) (count! 'second)]
        [(third) (count! 'third)])))
  (let ([ran (vector->list (hashtable-values counts))])
    (check-equal? 3 (length ran))
    (check-compare <= 2000 (apply min ran))
    (check-compare >= (* 1.2 (apply min ran)) (apply max ran))))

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

(test "23: cleanup can not draw or skip"
  (for-each
    (lambda (cleanup)
      (check (contains?
               (report-of (lambda () (check-property ([x small]) (after-case cleanup))))
               "no property is running a case")))
    (list (lambda () (draw small)) (lambda () (assume #f)) (lambda () (after-case void)))))

(test "a generator that has no end fails, with its case, and is not shrunk"
  (define (tree) (draw (weighted (cons 1 small) (cons 2 (list-of tree 0 4)))))
  (define runs 0)
  (define report (report-of (lambda () (check-property ([x tree]) (set! runs (+ runs 1))))))
  (define lines (text-lines report))
  (check-equal? 2 (length lines))
  (check (starts-with? "  case " (cadr lines)))
  (check (contains? (cadr lines) " drew more than 1000000 values; CHECK_SEED=1 CHECK_CASE="))
  (check-compare > 100 runs)
  (check (contains?
           (report-of (lambda () (check-property ([x small]) (check-property ([y tree]) #t))))
           " drew more than 1000000 values\n")))

(test "a check that failed before a draw without end is the failure"
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (check (< x 10))
          (when (>= x 10) (let loop () (draw boolean) (loop)))))))
  (check (contains? report "(< x 10) is false")))

(test "the heading has the place of the first failure"
  (define report
    (report-of (lambda () (check-property ([x small]) (check (not 'here)) (check #f)))))
  (define (place line) (substring line 0 (- (string-length line) (string-length (memp-colon line)))))
  (define (memp-colon line)
    (let loop ([i 0] [colons 0])
      (if (= colons 3)
          (substring line (- i 1) (string-length line))
          (loop (+ i 1) (if (char=? (string-ref line i) #\:) (+ colons 1) colons)))))
  (define lines (text-lines report))
  (check (contains? (cadr lines)
           (format "case 1 failed at ~a; CHECK_SEED=1"
             (place (find (lambda (line) (contains? line " > case 1")) lines))))))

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
