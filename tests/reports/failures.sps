(import (chezscheme) (test) (property))

(define letter (char-in #\a #\z))

(define (string-insert text at new)
  (string-append (substring text 0 at) new (substring text at (string-length text))))

;; Undoing an insert of three characters removes only two.
(define-record-type editor
  (fields (mutable text) (mutable inserts))
  (protocol (lambda (new) (lambda () (new "" '())))))
(define (editor-insert! e at new)
  (editor-text-set! e (string-insert (editor-text e) at new))
  (editor-inserts-set! e (cons (cons at (min 2 (string-length new))) (editor-inserts e))))
(define (editor-undo! e)
  (let ([at (caar (editor-inserts e))] [size (cdar (editor-inserts e))] [text (editor-text e)])
    (editor-inserts-set! e (cdr (editor-inserts e)))
    (editor-text-set! e
      (string-append (substring text 0 at) (substring text (+ at size) (string-length text))))))

(test "undo gives back each earlier text"
  (check-property ()
    (let ([e (make-editor)] [texts '("")])
      (do-steps 30
        [(insert [at (integer-in 0 (string-length (car texts)))]
                 [s (string-of letter 1 3)])
         (editor-insert! e at s)
         (set! texts (cons (string-insert (car texts) at s) texts))]
        [(undo) (where (pair? (cdr texts)))
         (editor-undo! e)
         (set! texts (cdr texts))]
        [always (check-equal? (car texts) (editor-text e))]))))

(test "a list with a value for each binding, and a draw in the body"
  (check-property ([xs (list-of (integer-in 0 99) 0 9)]
                   [flag boolean])
    (let ([n (draw (integer-in 1 5))])
      (check-equal? xs (if (and flag (> (length xs) n)) (reverse xs) xs)))))

(define (find-place x xs)
  (cond
    [(null? xs) (error 'find-place "no place for" x) #f]
    [(= x (car xs)) 0]
    [else (+ 1 (find-place x (cdr xs)))]))

(test "a raise"
  (check-property ([x (integer-in 0 9)])
    (check (find-place x '(0 1 2 3)))))

(test "a body that returns #f"
  (check-property ([x (integer-in 0 9)] [y (integer-in 0 9)])
    (= (- x y) (- y x))))

(test "always returns #f"
  (check-property ()
    (let ([n 0])
      (do-steps 9
        [(add [k (integer-in 0 9)]) (set! n (+ n k))]
        [always (< n 30)]))))

(test "nothing drawn"
  (check-property () (check (= 1 2))))

(test "cleanup"
  (check-property ([x (integer-in 0 9)])
    (after-case (lambda () (when (> x 6) (error 'clean "left open") #f)))))

(test "a generator that raises in the arguments of a step"
  (check-property ()
    (do-steps 9
      [(pick [n (integer-in 0 9)]
             [x (lambda () (if (> n 2) (error 'pick "none left") (draw boolean)))])
       (void)])))

(test "a wrong use of the library"
  (check-property ()
    (check (= 1 (+ 1 (draw 'x))))))

(test "a wrong use in a test inside a property"
  (check-property ()
    (test "inner"
      (check (= 1 (+ 1 (draw 'x)))))))

(check-property ([x (integer-in 0 9)]) (check (< x 5)))
