(import (chezscheme) (test) (property))

(define (sample generator count)
  (let ([xs '()])
    (parameterize ([property-cases count])
      (check-property ([x generator]) (set! xs (cons x xs))))
    xs))
(define (how-many good? xs) (length (filter good? xs)))
(define (within? low x high) (<= low x high))

(define surrogate-free
  (lambda (c) (let ([n (char->integer c)]) (not (<= #xD800 n #xDFFF)))))

(test "24: integers reach 0, both bounds and both signs, near 0 and far from it"
  (define low (- (expt 10 12)))
  (define high (expt 10 15))
  (define xs (sample (integer-in low high) 2000))
  (check (for-all (lambda (x) (<= low x high)) xs))
  (for-each
    (lambda (good?) (check-compare <= 10 (how-many good? xs)))
    (list zero? positive? negative?
      (lambda (x) (= x low)) (lambda (x) (= x high))
      (lambda (x) (<= 1 (abs x) 100))
      (lambda (x) (> (abs x) (expt 10 10))))))

(test "24: every integer of a small range is reached"
  (for-each
    (lambda (range)
      (let ([xs (sample (integer-in (car range) (cadr range)) 2000)])
        (do ([i (car range) (+ i 1)]) ((> i (cadr range)))
          (check-compare <= 10 (how-many (lambda (x) (= x i)) xs)))))
    '((0 9) (-9 0) (-5 5) (100 109) (-109 -100) (3 3))))

(test "25: every element and every alternative appears"
  (define items '(a b c d e f g))
  (for-each
    (lambda (generator)
      (let ([xs (sample generator 2000)])
        (for-each
          (lambda (item) (check (within? 200 (how-many (lambda (x) (eq? x item)) xs) 380)))
          items)))
    (list (element-of items) (element-of (list->vector items))
      (apply one-of (map constant items)))))

(test "26: weights and booleans come in proportion"
  (define xs (sample (weighted (cons 1 (constant 'a)) (cons 3 (constant 'b)) (cons 6 (constant 'c))) 5000))
  (check (within? 400 (how-many (lambda (x) (eq? x 'a)) xs) 600))
  (check (within? 1350 (how-many (lambda (x) (eq? x 'b)) xs) 1650))
  (check (within? 2800 (how-many (lambda (x) (eq? x 'c)) xs) 3200))
  (check (within? 2300 (how-many values (sample boolean 5000)) 2700)))

(test "27: lists have none, one, many and the most elements"
  (define lengths (map length (sample (list-of boolean 0 20) 2000)))
  (check (for-all (lambda (n) (<= 0 n 20)) lengths))
  (do ([n 0 (+ n 1)]) ((> n 20))
    (check-compare <= 20 (how-many (lambda (x) (= x n)) lengths)))
  (check-equal? '(3) (list-sort < (fold-left (lambda (out n) (if (memv n out) out (cons n out))) '()
                                    (map length (sample (list-of boolean 3 3) 50)))))
  (check-equal? '() (car (sample (list-of boolean 0 0) 5))))

(test "27: a quarter of the cases run every step they may, and half run few"
  (define counts '())
  (parameterize ([property-cases 2000])
    (check-property ()
      (let ([count 0])
        (do-steps 24 [(step) (set! count (+ count 1))])
        (set! counts (cons count counts)))))
  (check (within? 480 (how-many (lambda (n) (= n 24)) counts) 760))
  (check (within? 900 (how-many (lambda (n) (<= n 6)) counts) 1300))
  (check-compare <= 20 (how-many zero? counts))
  (check-compare <= 100 (how-many (lambda (n) (< 6 n 24)) counts)))

(test "28: independent draws do not repeat each other"
  (define big (integer-in 0 (expt 2 60)))
  (define pairs (sample (list-of big 2 2) 1000))
  (check-compare > 60 (how-many (lambda (p) (= (car p) (cadr p))) pairs))
  (let ([first-of-case (map car pairs)] [seen (make-hashtable equal-hash equal?)])
    (for-each (lambda (x) (hashtable-set! seen x #t)) first-of-case)
    (check-compare < 600 (hashtable-size seen))))

(test "29: no character is a surrogate, and the awkward ones appear"
  (define cs (sample char 5000))
  (define across (sample (char-in #\xD7F0 #\xE00F) 2000))
  (check (for-all char? cs))
  (check (for-all surrogate-free (append cs across)))
  (check-equal? 32 (let ([seen (make-eqv-hashtable)])
                     (for-each (lambda (c) (hashtable-set! seen c #t)) across)
                     (hashtable-size seen)))
  (for-each (lambda (c) (check (memv c cs)))
    '(#\a #\Z #\0 #\space #\newline #\( #\" #\\ #\nul #\return #\x301 #\x1F600 #\x202E #\xFEFF #\x10FFFF))
  (check-compare <= 3000 (how-many (lambda (c) (char<=? #\space c #\~)) cs))
  (check-compare <= 200 (how-many (lambda (c) (char>? c #\x3000)) cs)))

(test "29: letters whose case does not come back appear in a run of 100 cases"
  (define (comes-back? c) (char=? c (char-downcase (char-upcase c))))
  (define (found? seed)
    (parameterize ([property-seed seed])
      (exists
        (lambda (s)
          (exists (lambda (c) (and (char-lower-case? c) (not (comes-back? c)))) (string->list s)))
        (sample (string-of char 0 20) 100))))
  (check-equal? 20 (how-many found? (map add1 (iota 20)))))

(test "a character range is reached from end to end and no further"
  (define cs (sample (char-in #\a #\e) 1000))
  (check (for-all (lambda (c) (char<=? #\a c #\e)) cs))
  (for-each (lambda (c) (check (memv c cs))) (string->list "abcde")))

(test "mapped, constant and such-that"
  (check (for-all even? (sample (mapped (lambda (n) (* 2 n)) (integer-in 0 99)) 100)))
  (check-equal? '(x x x) (sample (constant 'x) 3))
  (check (for-all odd? (sample (such-that odd? (integer-in 0 99)) 100)))
  (check (for-all string? (sample (string-of char 0 9) 100))))

(test "tuple draws one value from each generator, in order"
  (define order '())
  (define (noted name) (lambda () (set! order (cons name order)) (draw (constant name))))
  (check-equal? '((a b c)) (sample (tuple (noted 'a) (noted 'b) (noted 'c)) 1))
  (check-equal? '(c b a) order)
  (check-equal? '(()) (sample (tuple) 1))
  (check (for-all (lambda (x) (and (boolean? (car x)) (<= 3 (cadr x) 9) (null? (cddr x))))
           (sample (tuple boolean (integer-in 3 9)) 100))))

(test "changing the list given to element-of does not change what it draws"
  (define items (vector 1 2 3))
  (define generator (element-of items))
  (vector-fill! items 'changed)
  (check (for-all number? (sample generator 20))))

(test "generators refuse bad arguments when they are made"
  (define ok boolean)
  (let-syntax ([refused (syntax-rules () [(_ e ...) (begin (check-raises assertion-violation? e) ...)])])
    (refused
      (integer-in 1 0) (integer-in 0.5 2) (integer-in 'a 2) (integer-in 0 +inf.0)
      (char-in #\b #\a) (char-in 1 2) (char-in #\a "b")
      (list-of 5 0 1) (list-of ok -1 1) (list-of ok 2 1) (list-of ok 0 1.0)
      (string-of ok 3 2) (string-of "a" 0 2)
      (element-of '()) (element-of '#()) (element-of 5)
      (one-of ok 5)
      (weighted) (weighted (cons 0 ok)) (weighted (cons -1 ok)) (weighted (cons 1 5))
      (weighted (cons 1.5 ok)) (weighted ok)
      (mapped 1 ok) (mapped list 1)
      (such-that 1 ok) (such-that odd? 1) (tuple ok 1))))
