(define (text-lines text)
  (let ([p (open-input-string text)])
    (let loop ([lines '()])
      (let ([line (get-line p)])
        (if (eof-object? line) (reverse lines) (loop (cons line lines)))))))

(define (starts-with? prefix line)
  (let ([n (string-length prefix)])
    (and (>= (string-length line) n) (string=? prefix (substring line 0 n)))))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? (substring text i (+ i n)) part) (loop (+ i 1)))))))

(define (report-of thunk)
  (let ([report #f])
    (parameterize ([failure-receiver (lambda (position raised text) (set! report (text)) #t)])
      (thunk))
    report))

(define (reported-lines report)
  (map (lambda (line) (substring line 4 (string-length line)))
       (filter (lambda (line)
                 (and (starts-with? "    " line) (not (starts-with? "    actual: " line))))
               (text-lines report))))

(define (reported-value name report)
  (let* ([prefix (format "~s = " name)]
         [line (find (lambda (line) (starts-with? prefix line)) (reported-lines report))])
    (read (open-input-string (substring line (string-length prefix) (string-length line))))))
