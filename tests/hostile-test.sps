(import (chezscheme) (test) (property) (only (property trials) library-paths))

(include "tests/reported.ss")

(define small (integer-in 0 1000))

(define (in-threads count thunk)
  (let ([m (make-mutex)] [c (make-condition)] [left count])
    (do ([i 0 (+ i 1)]) ((= i count))
      (fork-thread (lambda () (thunk i) (with-mutex m (set! left (- left 1)) (condition-signal c)))))
    (with-mutex m (let wait () (unless (= left 0) (condition-wait c m) (wait))))))

(define (in-thread thunk)
  (let ([m (make-mutex)] [c (make-condition)] [done? #f] [result #f])
    (fork-thread
      (lambda ()
        (let ([x (guard (e [#t e]) (thunk))])
          (with-mutex m (set! result x) (set! done? #t) (condition-signal c)))))
    (with-mutex m (let wait () (unless done? (condition-wait c m) (wait))))
    result))

(define (name-in line)
  (let loop ([i 0])
    (if (starts-with? " in " (substring line i (string-length line)))
        (substring line (+ i 4) (string-length line))
        (loop (+ i 1)))))

(define (message-of x)
  (call-with-string-output-port (lambda (p) (display-condition x p))))

(test "a check that fails in a thread the body waits for fails the case, and shrinks"
  (check-equal? 300
    (reported-value 'x
      (report-of
        (lambda ()
          (check-property ([x small])
            (in-thread (lambda () (check (< x 300))))))))))

(test "a check that fails after its case has ended is not lost"
  (define gate (make-mutex))
  (define go (make-condition))
  (define open? #f)
  (define finished (make-condition))
  (define finished? #f)
  (define report
    (report-of
      (lambda ()
        (parameterize ([property-cases 1])
          (check-property ()
            (fork-thread
              (lambda ()
                (with-mutex gate (let wait () (unless open? (condition-wait go gate) (wait))))
                (let ([port (open-output-string)])
                  (parameterize ([current-error-port port]) (check (not 'late)))
                  (with-mutex gate
                    (set! finished? (get-output-string port))
                    (condition-signal finished))))))))))
  (check-equal? #f report)
  (with-mutex gate
    (set! open? #t)
    (condition-broadcast go)
    (let wait () (unless finished? (condition-wait finished gate) (wait))))
  (check (contains? finished? "(not 'late) is false")))

(test "drawing, skipping and asking for cleanup in another thread are refused"
  (check-property ([x small])
    (for-each
      (lambda (thunk)
        (let ([e (in-thread thunk)])
          (check (assertion-violation? e))
          (check (contains? (message-of e) "called in another thread than the property's"))))
      (list (lambda () (draw small)) (lambda () (assume #f)) (lambda () (after-case void))
        (lambda () (do-steps 5 [(step) (void)]))))))

(test "drawing outside a property, or calling a generator without draw, is refused"
  (check-raises assertion-violation? (draw small))
  (check-raises assertion-violation? (small))
  (check-raises assertion-violation? (assume #f))
  (check-raises assertion-violation? (after-case void))
  (check-raises assertion-violation? (do-steps 5 [(step) (void)]))
  (check-property ()
    (for-each (lambda (g) (check-raises assertion-violation? (g)))
      (list small boolean char (char-in #\a #\b) (string-of char 0 2) (list-of char 0 2)
        (element-of '(1)) (one-of char) (weighted (cons 1 char)) (such-that char? char)))))

(test "what is not a generator is refused by name"
  (define (message thunk) (guard (e [#t (message-of e)]) (thunk)))
  (check (contains? (report-of (lambda () (check-property ([x 5]) #t))) "5 is not a generator"))
  (check (contains? (report-of (lambda () (check-property () (draw "s")))) "\"s\" is not a generator")))

(test "a handler that catches everything does not catch a skip, a stop or a failed check"
  (define after-skip 0)
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (guard (e [#t (set! after-skip (+ after-skip 1))])
            (assume (even? x))
            (check (< x 100))
            (draw (list-of small 0 5)))))))
  (check-equal? 0 after-skip)
  (check-equal? 100 (reported-value 'x report)))

(test "a raise the body handles is not a failure"
  (check-property ([x small])
    (check-equal? 'handled (guard (e [#t 'handled]) (error 'f "no" x))))
  (check-property ([x small])
    (check-raises error? (error 'f "no" x))))

(test "a body that leaves by its own continuation passes, or fails by what it returns"
  (check-property ([x small])
    (call/cc (lambda (return) (when (> x 5) (return #t)) (check (<= x 5)) #t)))
  (check-equal? 6
    (reported-value 'x
      (report-of
        (lambda ()
          (check-property ([x small])
            (call/cc (lambda (return) (when (> x 5) (return #f)) #t))))))))

(test "a generator that is left early draws and shrinks, and later draws are still listed"
  (define report
    (report-of
      (lambda ()
        (check-property ([x (lambda ()
                              (call/cc
                                (lambda (return)
                                  (draw (list-of (lambda ()
                                                   (let ([n (draw small)])
                                                     (if (> n 900) (return (list 'left n)) n)))
                                          0 10)))))])
          (draw (constant 'after))
          (check (not (and (pair? x) (eq? (car x) 'left))))))))
  (check-equal? '("x = (left 901)" "draw 1 = after") (reported-lines report)))

(test "a case that had ended cannot be entered again"
  (define saved #f)
  (define again? #t)
  (check-raises
    (lambda (e) (contains? (message-of e) "a case that had ended was entered again"))
    (check-property ()
      (if saved
          (when again? (set! again? #f) (saved #f))
          (call/cc (lambda (k) (set! saved k))))
      #t)))

(test "an escape out of the whole property leaves nothing behind"
  (check-equal? 'out
    (call/cc (lambda (out) (check-property ([x small]) (out 'out)))))
  (check-raises assertion-violation? (draw small))
  (check-equal? #f (failure-receiver))
  (check-equal? 1 (reported-value 'x
                    (report-of (lambda () (check-property ([x small]) (= x 0)))))))

(test "a generator that raises on a smaller value does not end the search"
  (define (picky n) (if (= n 0) (error 'picky "cannot make" n) n))
  (parameterize ([property-cases 1000])
    (do ([seed 1 (+ seed 1)]) ((> seed 20))
      (check-equal? 100
        (parameterize ([property-seed seed])
          (reported-value 'x
            (report-of
              (lambda ()
                (check-property ([x (lambda ()
                                      (let ([n (draw (integer-in 0 1000000))])
                                        (assume (> n 0))
                                        n))])
                  (picky x)
                  (check (< x 100)))))))))))

(test "a property inside a property fails at its own place, and shrinks with the outer one"
  (define report
    (report-of
      (lambda ()
        (check-property ([x small])
          (check-property ([y small])
            (check (< (+ x (min y 1)) 200)))))))
  (check-equal? 199 (reported-value 'x report))
  (check (contains? report "with the outer one > case "))
  (check (contains? report "    y = ")))

(test "a property inside a generator lists its own draws"
  (define report
    (report-of
      (lambda ()
        (check-property ([x (lambda ()
                              (check-property ([y small]) (check (< y 5)))
                              (draw small))])
          #t))))
  (check (find (lambda (line) (starts-with? "y = " line)) (reported-lines report))))

(test "a property inside a property draws from its own case"
  (define outer '())
  (define (outer-cases nested?)
    (let ([xs '()])
      (check-property ([x small])
        (when nested?
          (check-property ([y small]) (draw small) (assume (even? y))))
        (set! xs (cons (cons x (draw small)) xs)))
      xs))
  (check-equal? (outer-cases #f) (outer-cases #t)))

(test "a property inside a property has other cases in each case of the outer one"
  (define all '())
  (parameterize ([property-cases 10])
    (check-property ([x small])
      (let ([ys '()])
        (check-property ([y (integer-in 0 (expt 10 9))]) (set! ys (cons y ys)))
        (set! all (cons ys all)))))
  (check-equal? 10 (length all))
  (check (not (equal? (car all) (cadr all)))))

(test "one case replayed alone runs the property inside it as the whole run did"
  (define (report)
    (report-of
      (lambda ()
        (check-property ([x small])
          (check-property ([y small])
            (check (not (and (> x 500) (> y 900)))))))))
  (define all (report))
  (define line (cadr (text-lines all)))
  (define number
    (let ([p (open-input-string (substring line 7 (string-length line)))]) (number->string (read p))))
  (dynamic-wind
    (lambda () (putenv "CHECK_CASE" number))
    (lambda () (check-equal? all (report)))
    (lambda () (putenv "CHECK_CASE" ""))))

(test "a condition that is not an error passes through to the caller"
  (define-condition-type &stop &serious make-stop stop?)
  (check-raises stop? (check-property ([x small]) (raise (make-stop))))
  (check-property ([x small])
    (with-exception-handler
      (lambda (e) (check (warning? e)))
      (lambda () (warning 'f "careful")))))

(test "what the body parameterizes does not reach the report"
  (define body-port (open-output-string))
  (define report-port (open-output-string))
  (parameterize ([current-error-port report-port] [failure-receiver #f])
    (check-property ([x small])
      (parameterize ([current-error-port body-port] [print-radix 2] [print-length 1])
        (check (< x 4)))))
  (check-equal? "" (get-output-string body-port))
  (let ([report (get-output-string report-port)])
    (check (contains? report "    x = 4\n"))))

(test "properties in several threads give what they give in one"
  (define (search seed)
    (parameterize ([property-seed seed])
      (report-of
        (lambda ()
          (check-property ([x (list-of small 0 20)]) (check (equal? x (reverse x))))))))
  (define seeds (iota 8))
  (define alone (map search seeds))
  (define m (make-mutex))
  (define c (make-condition))
  (define results '())
  (for-each
    (lambda (seed)
      (fork-thread
        (lambda ()
          (let ([report (search seed)])
            (with-mutex m
              (set! results (cons (cons seed report) results))
              (condition-signal c))))))
    seeds)
  (with-mutex m
    (let wait () (unless (= (length results) 8) (condition-wait c m) (wait))))
  (check-equal? alone (map (lambda (seed) (cdr (assv seed results))) seeds)))

(test "reports from several threads each keep their parts together"
  (define port (open-output-string))
  (parameterize ([current-error-port port])
    (in-threads 8
      (lambda (i)
        (test (format "thread ~a" i)
          (check-property ([x (list-of small 0 20)]) (check (equal? x (reverse x))))))))
  (let loop ([lines (text-lines (get-output-string port))] [heading #f] [reports 0])
    (cond
      [(null? lines) (check-equal? 8 reports)]
      [(contains? (car lines) " > case ")
       (check (starts-with? (string-append (name-in heading) " > ") (name-in (car lines))))
       (loop (cdr lines) heading (+ reports 1))]
      [(contains? (car lines) " > thread ") (loop (cdr lines) (car lines) reports)]
      [else (loop (cdr lines) heading reports)])))

(test "the heading leaves the port's buffer before the body goes on"
  (define path (format "build/heading-~a.txt" (get-process-id)))
  (define port
    (open-file-output-port path (file-options no-fail) (buffer-mode block) (native-transcoder)))
  (define seen #f)
  (parameterize ([current-error-port port])
    (check-property ([x small])
      (check (< x 10))
      (unless (or seen (< x 10)) (set! seen (call-with-input-file path get-string-all)))))
  (close-port port)
  (delete-file path)
  (check (and (string? seen) (contains? seen "CHECK_CASE="))))

(test "a failure whose report can not be written is still reported"
  (define-record-type broken)
  (record-writer (record-type-descriptor broken) (lambda (x p write) (error 'broken "no")))
  (let ([report (report-of (lambda () (check-property ([x small]) (check-equal? x (make-broken)))))])
    (check (contains? report "    x = 0\n"))
    (check (contains? report "the failure's own report could not be written"))))

(test "every file of the library is left out of a raise's place"
  (check-equal?
    (list-sort string<?
      (cons "src/property.sls"
        (map (lambda (name) (string-append "src/property/" name)) (directory-list "src/property"))))
    (list-sort string<? library-paths)))

(test "values that are hard to write are reported"
  (define (line generator)
    (car (reported-lines (report-of (lambda () (check-property ([x generator]) #f))))))
  (define cycle (list 1 2))
  (define shared (let loop ([i 60] [x '()]) (if (= i 0) x (loop (- i 1) (cons x x)))))
  (define-record-type broken)
  (define-record-type point (fields x y))
  (set-cdr! (cdr cycle) cycle)
  (record-writer (record-type-descriptor broken) (lambda (x p write) (error 'broken "no")))
  (check-equal? "x = #0=(1 2 . #0#)" (line (constant cycle)))
  (check (starts-with? "x = (#0=(#1=(" (line (constant shared))))
  (check-equal? "x = a value that could not be written" (line (constant (make-broken))))
  (check-equal? "x = #[point 1 (2)]" (line (constant (make-point 1 '(2)))))
  (check-equal? "x = (\"a\" \"a\")" (line (let ([s "a"]) (constant (list s s)))))
  (check-equal? "x = \"\\xE9;\\x202E;\"" (line (constant "\xE9;\x202E;")))
  (check-equal? "x = \"\xE9;\"" (line (constant "\xE9;"))))

(test "a long value is cut, with its length"
  (define line
    (car (reported-lines
           (report-of (lambda () (check-property ([x (constant (make-string 9000 #\a))]) #f))))))
  (check-equal? (string-append "x = \"" (make-string 3999 #\a) "... (9002 characters)") line)
  (check-equal? (string-append "x = \"" (make-string 3998 #\a) "\"")
    (car (reported-lines
           (report-of (lambda () (check-property ([x (constant (make-string 3998 #\a))]) #f)))))))
