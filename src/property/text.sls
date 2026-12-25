(library (property text)
  (export value->text attempted-text)
  (import (chezscheme))

  (define most-characters 4000)

  (define (failure? x) (or (not (condition? x)) (error? x) (violation? x)))

  ;; The first characters that write-to writes, up to most, and how many there were.
  ;; When whole? is #f, writing stops once there are more than most.
  (define (written write-to most whole?)
    (let ([kept (open-output-string)] [count 0])
      (call/cc
        (lambda (stop)
          (define (write! characters start n)
            (let ([room (max 0 (- most count))])
              (display (substring characters start (+ start (min n room))) kept))
            (set! count (+ count n))
            (unless (or whole? (<= count most)) (stop (void)))
            n)
          (let ([p (make-custom-textual-output-port "value" write! #f #f #f)])
            (write-to p)
            (flush-output-port p))))
      (values (get-output-string kept) count)))

  (define (misleading? c)
    (and (not (char=? c #\space))
         (memq (char-general-category c) '(Cc Cf Cn Co Mn Me Zl Zp Zs))))

  ;; print-graph marks every shared string, which is hard to read, but it is all that
  ;; ends for a cycle; so a value is written plainly first, up to the most characters.
  (define (write-value x)
    (define (to-port p) (write x p))
    (let-values ([(text count) (parameterize ([print-graph #f]) (written to-port most-characters #f))])
      (if (<= count most-characters)
          text
          (let-values ([(text count)
                        (parameterize ([print-graph #t]) (written to-port most-characters #t))])
            (if (<= count most-characters)
                text
                (format "~a... (~a characters)" text count))))))

  ;; Limits both set keep write from looking for cycles before it writes.
  (define (value->text x)
    (parameterize ([print-length (greatest-fixnum)]
                   [print-level (greatest-fixnum)]
                   [print-gensym #f])
      (guard (e [(failure? e) "a value that could not be written"])
        (let ([text (write-value x)])
          (if (exists misleading? (string->list text))
              (parameterize ([print-unicode #f]) (write-value x))
              text)))))

  (define (attempted-text text)
    (guard (e [(failure? e) "the failure's own report could not be written\n"])
      (text))))
