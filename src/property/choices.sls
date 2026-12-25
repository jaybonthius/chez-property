(library (property choices)
  (export choice-value choice-low choice-high choice-simplest choice-distance
          span-kind span-start span-end span-parent

          source make-source source-prng source-stop source-stop-set! source-thread source-open?
          source-open?-set! source-recording?
          choose another? with-span

          tape-choices tape-spans source-tape)
  (import (chezscheme))

  (define-record-type choice
    (sealed #t)
    (fields value low high simplest))

  (define (choice-distance c) (abs (- (choice-value c) (choice-simplest c))))

  ;; The choices from start to end made one part of a value. Cutting or replacing whole
  ;; spans is what keeps a shortened tape meaningful.
  (define-record-type span
    (sealed #t)
    (fields kind start parent (mutable end)))

  ;; Where a case's choices come from: random numbers when it has a prng, or else the
  ;; replayed values, and the simplest choice after the last of those.
  (define-record-type source
    (fields prng replayed limit recording? thread
            (mutable stop) (mutable open?)
            (mutable count) (mutable choices) (mutable spans) (mutable parent))
    (protocol
      (lambda (new)
        (lambda (prng replayed limit recording?)
          (new prng replayed limit recording? (get-thread-id) #f #t 0 '() '() #f)))))

  ;; An input made for another path through the property can hold a value that is out of
  ;; range here, and the nearest one is most like it.
  (define (replayed-choice s low high simplest)
    (let ([values (source-replayed s)] [i (source-count s)])
      (if (fx< i (vector-length values))
          (max low (min high (vector-ref values i)))
          simplest)))

  (define (record-choice! s x low high simplest)
    (when (eqv? (source-count s) (source-limit s)) ((source-stop s) 'overrun))
    (when (source-recording? s)
      (source-choices-set! s (cons (make-choice x low high simplest) (source-choices s))))
    (source-count-set! s (fx+ (source-count s) 1)))

  ;; sampled is evaluated only when the source is random, and sees its prng as g.
  (define-syntax choose
    (syntax-rules ()
      [(_ s low high simplest (g) sampled)
       (let* ([g (source-prng s)]
              [x (if g sampled (replayed-choice s low high simplest))])
         (record-choice! s x low high simplest)
         x)]))

  ;; Whether there is another element, after i of them, where a random source has decided
  ;; on n. It is a choice even when the bounds leave none, so that every element's choices
  ;; look alike and those of any one can be cut out.
  (define (another? s i low high n)
    (let ([least (if (fx< i low) 1 0)] [most (if (fx< i high) 1 0)])
      (fx= 1 (choose s least most least (g) (if (fx< i n) most least)))))

  (define (open-span! s kind)
    (let ([p (make-span kind (source-count s) (source-parent s) #f)])
      (source-spans-set! s (cons p (source-spans s)))
      (source-parent-set! s p)
      p))

  ;; A body that escapes leaves spans open inside the one being closed.
  (define (close-spans! s outermost)
    (let loop ([p (source-parent s)])
      (when p
        (span-end-set! p (source-count s))
        (source-parent-set! s (span-parent p))
        (unless (eq? p outermost) (loop (span-parent p))))))

  (define-syntax with-span
    (syntax-rules ()
      [(_ s kind body)
       (if (source-recording? s)
           (let* ([p (open-span! s kind)] [x body])
             (close-spans! s p)
             x)
           body)]))

  (define-record-type tape
    (sealed #t)
    (fields choices spans))

  (define (source-tape s)
    (close-spans! s #f)
    (make-tape
      (list->vector (reverse (source-choices s)))
      (list->vector (reverse (source-spans s))))))
