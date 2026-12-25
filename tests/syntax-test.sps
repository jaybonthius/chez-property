(import (chezscheme) (test) (property))

(define names (environment '(chezscheme) '(property)))
(define (refused form)
  (guard (e [(syntax-violation? e) (condition-who e)]) (expand form names) 'accepted))

(test "a form that is wrong is refused by name"
  (for-each
    (lambda (form) (check-equal? 'check-property (refused form)))
    '((check-property)
      (check-property ([x boolean]))
      (check-property (x) #t)
      (check-property ([x]) #t)
      (check-property ([5 boolean]) #t)
      (check-property x #t)))
  (for-each
    (lambda (form) (check-equal? 'do-steps (refused form)))
    '((do-steps)
      (do-steps 5)
      (do-steps 5 [always #t])
      (do-steps 5 [(step)])
      (do-steps 5 [step #t])
      (do-steps 5 [("step") #t])
      (do-steps 5 [(step x) #t])
      (do-steps 5 [(step [5 boolean]) #t])
      (do-steps 5 [always #t] [(step) #t])
      (do-steps 5 [(step) #t] [always])))
  (check-equal? 'accepted
    (refused '(do-steps 5 [(step [x boolean]) (where #t) (define y x) y] [always (define z 1) z]))))

(test "where and always are refused anywhere else"
  (check-equal? 'where (refused '(where #t)))
  (check-equal? 'where (refused '(do-steps 5 [(step) (where #t)])))
  (check-equal? 'where (refused '(do-steps 5 [(step) #t (where #t)])))
  (check-equal? 'always (refused '(list always))))

(test "a step's own names are not taken for the forms' words"
  (check-property ()
    (let ([always 1] [n 0])
      (do-steps 5
        [(always) (where (= n n)) (set! n (+ n always))])
      (check (<= 0 n 5)))))

(test "bindings are made in order, and each sees those before it"
  (define order '())
  (define (noted name) (lambda () (set! order (cons name order)) name))
  (parameterize ([property-cases 1])
    (check-property ([a (noted 'a)] [b (noted (list a 'b))] [a (noted (list b 'c))])
      (check-equal? '((a b) c) a)))
  (check-equal? '(a (a b) ((a b) c)) (reverse order)))

(test "do-steps wants a number of steps"
  (for-each
    (lambda (most)
      (check-property ()
        (check-raises assertion-violation? (do-steps most [(step) (void)]))))
    '(0 -1 1.5 a)))
