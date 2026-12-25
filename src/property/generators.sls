(library (property generators)
  (export integer-in boolean char-in char string-of list-of
          constant element-of one-of weighted mapped such-that)
  (import (chezscheme) (property random) (property choices) (property cases))

  (define (check-generator who g)
    (unless (procedure? g) (assertion-violationf who "~s is not a generator" g)))

  (define (check-range who low high)
    (unless (<= low high) (assertion-violationf who "~s is greater than ~s" low high)))

  (define (check-lengths who low high)
    (unless (and (fixnum? low) (fx>= low 0))
      (assertion-violationf who "~s is not a length" low))
    (unless (and (fixnum? high) (fx>= high 0))
      (assertion-violationf who "~s is not a length" high))
    (check-range who low high))

  (define (exact-integer? x) (or (fixnum? x) (bignum? x)))

  (define (integer-in low high)
    (unless (exact-integer? low)
      (assertion-violationf 'integer-in "~s is not an exact integer" low))
    (unless (exact-integer? high)
      (assertion-violationf 'integer-in "~s is not an exact integer" high))
    (check-range 'integer-in low high)
    (let ([simplest (max low (min high 0))])
      (lambda ()
        (choose (generating-case 'integer-in) low high simplest
          (g) (sample-integer g low high simplest)))))

  (define (choose-below c n)
    (choose c 0 (fx- n 1) 0 (g) (sample-below g n)))

  (define (boolean)
    (fx= 1 (choose-below (generating-case 'boolean) 2)))

  (define first-surrogate #xD800)
  (define surrogates #x800)
  (define all-characters (- #x110000 surrogates))

  (define (character-index c)
    (let ([n (char->integer c)])
      (if (fx< n first-surrogate) n (fx- n surrogates))))
  (define (index->character i)
    (integer->char (if (fx< i first-surrogate) i (fx+ i surrogates))))

  (define (char-in low high)
    (unless (char? low) (assertion-violationf 'char-in "~s is not a character" low))
    (unless (char? high) (assertion-violationf 'char-in "~s is not a character" high))
    (unless (char<=? low high)
      (assertion-violationf 'char-in "~s is greater than ~s" low high))
    (let* ([first (character-index low)] [n (fx+ (fx- (character-index high) first) 1)])
      (lambda ()
        (index->character (fx+ first (choose-below (generating-case 'char-in) n))))))

  ;; ASCII from the simplest to read; the other characters follow in their own order.
  (define ascii
    (let ([plain (string-append
                   "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
                   " !\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~\n\t")])
      (string-append plain
        (list->string
          (filter (lambda (c) (not (memv c (string->list plain))))
                  (map integer->char (iota 128)))))))

  (define common-characters 97)

  ;; Each has broken programs: a null, a carriage return, characters that end lines or
  ;; join, a width of none or two, a case change that changes the length, a direction
  ;; mark, a byte-order mark, and the ends of the planes.
  (define awkward
    (string-append "\x0;\r\x1B;\x7F;\x85;\xA0;\x2028;\x301;\x200D;\x4E2D;\x1F600;"
      "\xDF;\x130;\x23A;\x202E;\xFEFF;\xFFFD;\xFFFF;\x10000;\x10FFFF;"))

  (define (plainness c)
    (if (char<? c #\x80)
        (let loop ([i 0]) (if (char=? c (string-ref ascii i)) i (loop (fx+ i 1))))
        (character-index c)))

  (define (char)
    (let ([i (choose (generating-case 'char) 0 (fx- all-characters 1) 0 (g)
               (case (sample-below g 8)
                 [(0) (plainness (string-ref awkward (sample-below g (string-length awkward))))]
                 [(1) (sample-integer g 0 (fx- all-characters 1) 0)]
                 [else (sample-below g common-characters)]))])
      (if (fx< i 128) (string-ref ascii i) (index->character i))))

  (define (list-of g low high)
    (check-generator 'list-of g)
    (check-lengths 'list-of low high)
    (lambda ()
      (let* ([c (generating-case 'list-of)]
             [prng (source-prng c)]
             [n (and prng (sample-count prng low high))])
        (with-span c 'list
          (let loop ([i 0] [items '()])
            (let ([longer (with-span c 'element
                            (and (another? c i low high n) (cons (g) items)))])
              (if longer (loop (fx+ i 1) longer) (reverse items))))))))

  (define (string-of g low high)
    (check-generator 'string-of g)
    (check-lengths 'string-of low high)
    (mapped list->string (list-of g low high)))

  (define (constant x) (lambda () x))

  (define (element-of items)
    (unless (or (and (list? items) (pair? items))
                (and (vector? items) (fx> (vector-length items) 0)))
      (assertion-violationf 'element-of "~s is not a list or vector with elements" items))
    (let ([items (if (list? items) (list->vector items) (vector-copy items))])
      (lambda ()
        (vector-ref items (choose-below (generating-case 'element-of) (vector-length items))))))

  (define (one-of generator . generators)
    (for-each (lambda (g) (check-generator 'one-of g)) (cons generator generators))
    (let ([generators (list->vector (cons generator generators))])
      (lambda ()
        (let ([c (generating-case 'one-of)])
          (with-span c 'alternative
            ((vector-ref generators (choose-below c (vector-length generators)))))))))

  (define (weighted . pairs)
    (for-each
      (lambda (p)
        (unless (and (pair? p) (fixnum? (car p)) (fx>= (car p) 0))
          (assertion-violationf 'weighted "~s is not a pair of a weight and a generator" p))
        (check-generator 'weighted (cdr p)))
      pairs)
    ;; The shrinker tries every alternative there is.
    (let ([pairs (filter (lambda (p) (fx> (car p) 0)) pairs)])
      (when (null? pairs)
        (assertion-violation 'weighted "no generator has a weight above 0"))
      (let* ([weights (list->vector (map car pairs))]
             [generators (list->vector (map cdr pairs))]
             [total (apply + (map car pairs))])
        (lambda ()
          (let ([c (generating-case 'weighted)])
            (with-span c 'alternative
              ((vector-ref generators
                 (choose c 0 (fx- (vector-length generators) 1) 0
                   (g) (sample-weighted g weights total))))))))))

  (define (mapped f g)
    (unless (procedure? f) (assertion-violationf 'mapped "~s is not a procedure" f))
    (check-generator 'mapped g)
    (lambda () (f (g))))

  (define most-tries 100)

  (define (such-that good? g)
    (unless (procedure? good?)
      (assertion-violationf 'such-that "~s is not a procedure" good?))
    (check-generator 'such-that g)
    (lambda ()
      (let ([c (generating-case 'such-that)])
        (let loop ([tries most-tries])
          (when (fx= tries 0) (assume #f))
          (let ([kept (with-span c 'try (let ([x (g)]) (and (good? x) (list x))))])
            (if kept (car kept) (loop (fx- tries 1)))))))))
