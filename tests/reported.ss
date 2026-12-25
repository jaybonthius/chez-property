(define (text-lines text)
  (let ([p (open-input-string text)])
    (let loop ([lines '()])
      (let ([line (get-line p)])
        (if (eof-object? line) (reverse lines) (loop (cons line lines)))))))

(define (starts-with? prefix line)
  (let ([n (string-length prefix)])
    (and (>= (string-length line) n) (string=? prefix (substring line 0 n)))))

;; The report of the failure in thunk, or #f when there is none.
(define (report-of thunk)
  (let ([report #f])
    (parameterize ([failure-receiver (lambda (position raised text) (set! report (text)) #t)])
      (thunk))
    report))

;; The lines a report gives for what was drawn.
(define (reported-lines report)
  (map (lambda (line) (substring line 4 (string-length line)))
       (filter (lambda (line)
                 (and (starts-with? "    " line) (not (starts-with? "    actual: " line))))
               (text-lines report))))

(define (reported-value name report)
  (let* ([prefix (format "~s = " name)]
         [line (find (lambda (line) (starts-with? prefix line)) (reported-lines report))])
    (read (open-input-string (substring line (string-length prefix) (string-length line))))))
