(import (chezscheme) (test) (property))

(include "tests/reported.ss")

;; An insert that starts where the one before it ended joins it, as typing does.
(define-record-type model (fields text earlier join))

(define (inserted text at new)
  (string-append (substring text 0 at) new (substring text at (string-length text))))
(define (deleted text start end)
  (string-append (substring text 0 start) (substring text end (string-length text))))

(define (model-insert m at new)
  (make-model
    (inserted (model-text m) at new)
    (if (eqv? at (model-join m)) (model-earlier m) (cons (model-text m) (model-earlier m)))
    (+ at (string-length new))))
(define (model-delete m start end)
  (make-model (deleted (model-text m) start end) (cons (model-text m) (model-earlier m)) #f))
(define (model-undo m) (make-model (car (model-earlier m)) (cdr (model-earlier m)) #f))

;; The editor keeps its changes, the newest first.
(define-record-type editor
  (fields bug (mutable text) (mutable changes) (mutable join?))
  (protocol (lambda (new) (lambda (bug) (new bug "" '() #f)))))

(define (editor-insert! e at new)
  (let* ([changes (editor-changes e)] [end (+ at (string-length new))]
         [joins? (and (pair? changes)
                      (eq? (caar changes) 'insert)
                      (eqv? at (caddar changes))
                      (or (editor-join? e) (eq? (editor-bug e) 'joins-after-undo)))])
    (editor-text-set! e (inserted (editor-text e) at new))
    (editor-changes-set! e
      (if joins?
          (cons (list 'insert (cadar changes) end) (cdr changes))
          (cons (list 'insert at end) changes)))
    (editor-join?-set! e #t)))
(define (editor-delete! e start end)
  (editor-changes-set! e
    (cons (list 'delete start (substring (editor-text e) start end)) (editor-changes e)))
  (editor-text-set! e (deleted (editor-text e) start end))
  (editor-join?-set! e #f))
(define (editor-undo! e)
  (let* ([change (car (editor-changes e))] [text (editor-text e)] [start (cadr change)])
    (editor-text-set! e
      (if (eq? (car change) 'insert)
          (deleted text start (caddr change))
          (inserted text
            (if (and (eq? (editor-bug e) 'misplaces-at-end)
                     (> start 0)
                     (= start (string-length text)))
                (- start 1)
                start)
            (caddr change))))
    (editor-changes-set! e (cdr (editor-changes e)))
    (editor-join?-set! e #f)))

(define letters (string-of (char-in #\a #\z) 1 3))

(define (shortest-steps seed bug)
  (let* ([runs 0]
         [report
          (parameterize ([property-seed seed] [property-cases 10000])
            (report-of
              (lambda ()
                (check-property ()
                  (set! runs (+ runs 1))
                  (let ([e (make-editor bug)] [m (make-model "" '() #f)])
                    (define (size) (string-length (model-text m)))
                    (do-steps 20
                      [(insert [at (integer-in 0 (size))] [new letters])
                       (editor-insert! e at new)
                       (set! m (model-insert m at new))]
                      [(delete [start (integer-in 0 (- (size) 1))]
                               [end (integer-in (+ start 1) (size))])
                       (where (> (size) 0))
                       (editor-delete! e start end)
                       (set! m (model-delete m start end))]
                      [(undo)
                       (where (pair? (model-earlier m)))
                       (editor-undo! e)
                       (set! m (model-undo m))]
                      [always (check-equal? (model-text m) (editor-text e))]))))))])
    (values
      (map (lambda (line) (read (open-input-string line))) (reported-lines report))
      runs)))

(define (count-letters steps)
  (fold-left (lambda (n step) (if (eq? (car step) 'insert) (+ n (string-length (caddr step))) n))
    0 steps))

(define table? (equal? (command-line-arguments) '("table")))

(define (check-share bug fewest least-steps least-text least-letters)
  (let loop ([seed 1] [short 0] [shortest 0] [runs 0] [most 0])
    (if (<= seed 100)
        (let-values ([(steps n) (shortest-steps seed bug)])
          (let ([short? (= (length steps) fewest)])
            (loop (+ seed 1)
              (if short? (+ short 1) short)
              (if (and short? (= (count-letters steps) least-letters)) (+ shortest 1) shortest)
              (+ runs n) (max most n))))
        (begin
          (when table?
            (printf "| editor, ~a | ~a steps: ~a, least text: ~a | ~a / ~a | ~,0f (~a) |\n"
              bug fewest short shortest least-steps least-text (/ runs 100.0) most))
          (check-compare <= least-steps short)
          (check-compare <= least-text shortest)))))

(test "undoing a delete at the end of the text"
  (check-share 'misplaces-at-end 3 68 53 2))

(test "an insert that joins one made before an undo"
  (check-share 'joins-after-undo 5 97 38 2))
