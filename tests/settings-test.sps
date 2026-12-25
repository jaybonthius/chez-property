(import (chezscheme) (test) (property))

(include "tests/reported.ss")

(define small (integer-in 0 1000))

(define-syntax with-variables
  (syntax-rules ()
    [(_ ([name value] ...) body1 body2 ...)
     (dynamic-wind
       (lambda () (putenv name value) ...)
       (lambda () body1 body2 ...)
       (lambda () (putenv name "") ...))]))

(define (cases-run)
  (let ([xs '()])
    (check-property ([x (list-of small 0 9)]) (set! xs (cons x xs)))
    (reverse xs)))

(define (failing-report)
  (report-of (lambda () (check-property ([x (list-of small 0 9)]) (< (length x) 7)))))

(define (replay-line report) (cadr (text-lines report)))
(define (variable name line)
  (let ([n (string-length name)])
    (let loop ([i 0])
      (if (string=? name (substring line i (+ i n)))
          (let digits ([j (+ i n 1)])
            (if (char-numeric? (string-ref line j))
                (digits (+ j 1))
                (substring line (+ i n 1) j)))
          (loop (+ i 1))))))

(test "3: the variables a report gives run that case only, and give the same report"
  (define all (parameterize ([property-seed 9]) (cases-run)))
  (define report (parameterize ([property-seed 9]) (failing-report)))
  (define line (replay-line report))
  (check-equal? "9" (variable "CHECK_SEED" line))
  (with-variables (["CHECK_SEED" (variable "CHECK_SEED" line)]
                   ["CHECK_CASE" (variable "CHECK_CASE" line)])
    (check-equal? report (failing-report))
    (let ([alone (cases-run)])
      (check-equal? 1 (length alone))
      (check (>= (length (car alone)) 7))
      (check-equal? (list-ref all (- (string->number (variable "CHECK_CASE" line)) 1))
        (car alone)))))

(test "3: skipped cases have numbers too"
  (define (report)
    (report-of
      (lambda () (check-property ([x small]) (assume (odd? x)) (check (< x 300))))))
  (define line (replay-line (report)))
  (with-variables (["CHECK_CASE" (variable "CHECK_CASE" line)])
    (check-equal? line (replay-line (report)))))

(test "CHECK_SEED wins over the property's own seed"
  (define with-3 (parameterize ([property-seed 3]) (cases-run)))
  (with-variables (["CHECK_SEED" "3"])
    (check-equal? with-3 (cases-run))
    (check-equal? with-3 (parameterize ([property-seed 8]) (cases-run)))))

(test "CHECK_SEED=random is one seed for the process, and the report has it"
  (define fixed (cases-run))
  (with-variables (["CHECK_SEED" "random"])
    (let ([cases (cases-run)])
      (check (not (equal? fixed cases)))
      (check-equal? cases (cases-run))
      (let ([seed (variable "CHECK_SEED" (replay-line (failing-report)))])
        (with-variables (["CHECK_SEED" seed])
          (check-equal? cases (cases-run)))))))

(test "CHECK_SEED=random is another seed in each process"
  (define program
    (format "~s ~s"
      '(import (chezscheme) (test) (property))
      '(check-property () #f)))
  (define (seed-of-a-process)
    (let-values ([(to-stdin from-stdout from-stderr pid)
                  (open-process-ports
                    (format "CHECK_SEED=random ~a -q --libdirs '~a'" (getenv "SCHEME")
                      (fold-left
                        (lambda (out p) (string-append out (car p) "::" (cdr p) ":")) ""
                        (library-directories)))
                    'block (native-transcoder))])
      (put-string to-stdin program)
      (close-port to-stdin)
      (variable "CHECK_SEED" (get-string-all from-stderr))))
  (check (not (string=? (seed-of-a-process) (seed-of-a-process)))))

(test "CHECK_CASE runs its case in every property, and says nothing when that passes"
  (with-variables (["CHECK_CASE" "57"])
    (check-equal? 1 (length (cases-run)))
    (check-equal? 1 (length (parameterize ([property-cases 5]) (cases-run))))
    (check-equal? #f (report-of (lambda () (check-property ([x small]) (assume #f)))))))

(test "a variable that is empty is as if it were not set"
  (with-variables (["CHECK_SEED" ""] ["CHECK_CASE" ""])
    (check-equal? 100 (length (cases-run)))))

(test "a variable that is not a number is an error"
  (for-each
    (lambda (value)
      (with-variables (["CHECK_SEED" value]) (check-raises error? (cases-run))))
    '("x" "-1" "1.5" " 1"))
  (for-each
    (lambda (value)
      (with-variables (["CHECK_CASE" value]) (check-raises error? (cases-run))))
    '("x" "0" "-1" "random")))

(test "the settings refuse what they cannot use"
  (for-each (lambda (x) (check-raises assertion-violation? (property-cases x))) '(0 -1 1.5 #f))
  (for-each (lambda (x) (check-raises assertion-violation? (property-seed x))) '(-1 1.5 random #f)))

(test "large seeds and near ones give different cases"
  (define (under seed) (parameterize ([property-seed seed]) (cdr (cases-run))))
  (check (not (equal? (under 0) (under 1))))
  (check (not (equal? (under (expt 10 30)) (under (+ (expt 10 30) 1)))))
  ;; A seed's cases are not another's moved by one.
  (check (not (member (car (under 2)) (filter (lambda (x) (> (length x) 2)) (under 1))))))
