(import (chezscheme) (test) (property))

(include "tests/reported.ss")

;; The challenges, but for the last, are those of github.com/jlink/shrinking-challenge.
(define seeds 100)
(define table? (equal? (command-line-arguments) '("table")))

(define (sum xs) (fold-left + 0 xs))

(define (smallest-failure seed g holds?)
  (let ([runs 0] [failed? #f])
    (let ([report (parameterize ([property-seed seed] [property-cases 1000000])
                    (report-of
                      (lambda ()
                        (check-property ([x g])
                          (when failed? (set! runs (+ runs 1)))
                          (let ([failed-before? failed?])
                            (set! failed? #t)
                            (and (holds? x) (begin (set! failed? failed-before?) #t)))))))])
      (values (reported-value 'x report) runs))))

(define (challenge name least g holds? smallest?)
  (let* ([outcomes (map (lambda (i)
                          (let-values ([(x runs) (smallest-failure (+ i 1) g holds?)]) (cons x runs)))
                     (iota seeds))]
         [count (length (filter (lambda (o) (smallest? (car o))) outcomes))])
    (when table?
      (let ([answers (make-hashtable equal-hash equal?)] [runs (map cdr outcomes)])
        (for-each (lambda (o) (hashtable-update! answers (car o) add1 0)) outcomes)
        (let ([usual (car (list-sort (lambda (a b) (> (cdr a) (cdr b)))
                            (vector->list (hashtable-cells answers))))])
          (printf "| ~a | ~a | ~a | ~a (~a) | `~s` |\n" name count (hashtable-size answers)
            (round (/ (sum runs) seeds)) (apply max runs) (car usual)))))
    (test name (check-compare <= least count))))

(when table?
  (printf "| Challenge | Smallest, of ~a | Answers | Runs, mean (max) | Usual answer |\n" seeds)
  (printf "|---|--:|--:|--:|---|\n"))

(define (int16 n) (- (modulo (+ n 32768) 65536) 32768))
(define (distinct xs) (fold-left (lambda (out x) (if (memv x out) out (cons x out))) '() xs))
(define (same-members? a b) (equal? (list-sort < a) (list-sort < b)))
(define int32 (integer-in (- (expt 2 31)) (- (expt 2 31) 1)))
(define positive-int32 (integer-in 1 (- (expt 2 31) 1)))

(let ([small-list (such-that (lambda (xs) (< (int16 (sum xs)) 256))
                    (list-of (integer-in -32768 32767) 0 10))])
  (challenge "bound5" seeds
    (list-of small-list 5 5)
    (lambda (p) (< (int16 (sum (map sum p))) 1280))
    (lambda (p) (and (member (remq '() p) '(((-1) (-32768)) ((-32768) (-1)))) #t))))

(challenge "large union list" seeds
  (list-of (list-of int32 0 20) 0 20)
  (lambda (xss) (< (length (distinct (apply append xss))) 5))
  (lambda (xss)
    (and (= (length xss) 1)
         (or (same-members? (car xss) '(-2 -1 0 1 2)) (same-members? (car xss) '(0 1 2 3 4))))))

(challenge "reverse" seeds
  (list-of int32 0 20)
  (lambda (xs) (equal? xs (reverse xs)))
  (lambda (xs) (member xs '((0 1) (1 0)))))

(let ()
  (define (expression depth)
    (define (binary op)
      (lambda ()
        (let* ([a (draw (expression (- depth 1)))] [b (draw (expression (- depth 1)))])
          (list op a b))))
    (let ([deeper (if (= depth 0) 0 1)])
      (weighted (cons 3 (integer-in -1000 1000))
                (cons deeper (binary '+))
                (cons deeper (binary '/)))))
  (define (divides-by-zero-literal? e)
    (and (pair? e)
         (or (and (eq? (car e) '/) (eqv? (caddr e) 0))
             (divides-by-zero-literal? (cadr e))
             (divides-by-zero-literal? (caddr e)))))
  (define (calculator name least evaluate)
    (challenge name least
      (expression 5)
      (lambda (e) (assume (not (divides-by-zero-literal? e))) (evaluate e) #t)
      (lambda (e) (member e '((/ 0 (+ 0 0)) (/ 0 (/ 0 1)))))))
  (define (evaluate e)
    (if (number? e)
        e
        (let* ([a (evaluate (cadr e))] [b (evaluate (caddr e))])
          (cond
            [(eq? (car e) '+) (+ a b)]
            [else (when (= b 0) (error 'evaluate "divided by 0")) (quotient a b)]))))
  (define (evaluate-in-tail-position e)
    (if (number? e)
        e
        ((if (eq? (car e) '+) + quotient)
         (evaluate-in-tail-position (cadr e))
         (evaluate-in-tail-position (caddr e)))))
  (calculator "calculator" seeds evaluate)
  ;; Such a raise is placed at the caller, so that one fault has several places, and
  ;; shrinking keeps to the first.
  (calculator "calculator, raise in tail position" 25 evaluate-in-tail-position))

(challenge "length list" seeds
  (lambda () (let ([n (draw (integer-in 1 100))]) (draw (list-of (integer-in 0 1000) n n))))
  (lambda (xs) (< (apply max xs) 900))
  (lambda (xs) (equal? xs '(900))))

(let ([pair (lambda () (let* ([a (draw positive-int32)] [b (draw positive-int32)]) (list a b)))])
  (define (difference name smallest bad?)
    (challenge name seeds
      pair
      (lambda (p) (or (< (car p) 10) (not (bad? (abs (- (car p) (cadr p)))))))
      (lambda (p) (equal? p smallest))))
  (difference "difference must not be zero" '(10 10) zero?)
  (difference "difference must not be small" '(10 6) (lambda (d) (<= 1 d 4)))
  (difference "difference must not be one" '(10 9) (lambda (d) (= d 1))))

(let ()
  (define (heap least depth)
    (weighted
      (cons 3 (constant '()))
      (cons (if (= depth 0) 0 2)
        (lambda ()
          (let* ([head (draw (integer-in least (- (expt 2 31) 1)))]
                 [a (draw (heap head (- depth 1)))]
                 [b (draw (heap head (- depth 1)))])
            (list head a b))))))
  (define (merge a b)
    (cond
      [(null? a) b]
      [(null? b) a]
      [(<= (car a) (car b)) (list (car a) (merge (caddr a) b) (cadr a))]
      [else (list (car b) (merge (caddr b) a) (cadr b))]))
  (define (to-list h)
    (let loop ([stack (list h)] [out '()])
      (cond
        [(null? stack) (reverse out)]
        [(null? (car stack)) (loop (cdr stack) out)]
        [else
         (loop (cons* (caddar stack) (cadar stack) (cdr stack)) (cons (caar stack) out))])))
  (define (wrongly-sorted h)
    (if (null? h) '() (cons (car h) (to-list (merge (cadr h) (caddr h))))))
  (challenge "binary heap" seeds
    (heap 0 6)
    (lambda (h)
      (let ([values (list-sort <= (to-list h))] [sorted (wrongly-sorted h)])
        (and (equal? sorted (list-sort <= sorted)) (equal? sorted values))))
    (lambda (h) (let ([values (to-list h)]) (and (= (length values) 4) (= (sum values) 1))))))

(challenge "coupling" seeds
  (list-of (integer-in 0 10) 0 20)
  (lambda (xs)
    (assume (for-all (lambda (x) (< x (length xs))) xs))
    (let ([v (list->vector xs)])
      (for-all
        (lambda (i) (let ([j (vector-ref v i)]) (or (= i j) (not (= (vector-ref v j) i)))))
        (iota (length xs)))))
  (lambda (xs) (equal? xs '(1 0))))

(let ()
  (define (remove-first x xs)
    (if (eqv? (car xs) x) (cdr xs) (cons (car xs) (remove-first x (cdr xs)))))
  (challenge "deletion" seeds
    (lambda ()
      (let* ([xs (draw (list-of int32 0 20))] [i (draw (integer-in 0 10))]) (list xs i)))
    (lambda (p)
      (assume (< (cadr p) (length (car p))))
      (let ([x (list-ref (car p) (cadr p))]) (not (memv x (remove-first x (car p))))))
    (lambda (p) (equal? p '((0 0) 0)))))

(challenge "distinct" seeds
  (list-of int32 0 20)
  (lambda (xs) (< (length (distinct xs)) 3))
  (lambda (xs) (or (same-members? xs '(0 1 -1)) (same-members? xs '(0 1 2)))))

(challenge "nested lists" seeds
  (list-of (list-of (constant 0) 0 20) 0 20)
  (lambda (xss) (<= (sum (map length xss)) 10))
  (lambda (xss) (equal? (map length xss) '(11))))

(let ()
  (define leaf (integer-in 0 9))
  (define (tree depth)
    (define (node)
      (let* ([a (draw (tree (- depth 1)))] [b (draw (tree (- depth 1)))]) (list a b)))
    (if (= depth 0) leaf (one-of leaf node)))
  (define (leaves x) (if (pair? x) (append (leaves (car x)) (leaves (cadr x))) (list x)))
  (challenge "equal leaves" 95
    (tree 4)
    (lambda (x) (let ([xs (remv 0 (leaves x))]) (= (length xs) (length (distinct xs)))))
    (lambda (x) (equal? x '(1 1)))))
