# chez-property

Property tests for Chez Scheme: a test states a rule, and the library makes the inputs, finds one that breaks the rule and shortens it.

```scheme
(import (chezscheme) (test) (property))

(define (insert x xs)
  (cond
    [(or (null? xs) (< x (car xs))) (cons x xs)]
    [(= x (car xs)) xs]
    [else (cons (car xs) (insert x (cdr xs)))]))
(define (sort-list xs) (fold-right insert '() xs))

(test "sorting keeps every element"
  (check-property ([xs (list-of (integer-in 0 99) 0 20)])
    (check-equal? (length xs) (length (sort-list xs)))))
```

writes to standard error:

```text
sort.sps:11:3: FAIL in sorting keeps every element
  case 2 failed at sort.sps:12:5; CHECK_SEED=1 CHECK_CASE=2 runs it alone
  shortest of 41 runs:
    xs = (0 0)
sort.sps:12:5: FAIL in sorting keeps every element > case 2
  expression: (length (sort-list xs))
  expected: 2
    actual: 1
```

A passing property writes nothing. A property fails when its body raises, returns `#f`, or fails a check of [chez-test](https://github.com/jaybonthius/chez-test), which it needs.

| Form | What it does |
|---|---|
| `(check-property ([name generator] ...) body1 body2 ...)` | Runs the body for 100 cases, the simplest first. The names are drawn in order, and a generator may use the names before it. |
| `(do-steps most clause1 clause2 ...)` | Runs up to `most` steps, each a clause chosen at random: all of them in a quarter of the cases, and few in most others. It stops after a failed check. |
| `[(name [argument generator] ...) (where test) body1 body2 ...]` | A clause of `do-steps`. `(where test)` may be left out; the step is chosen only when `test` is true, and `test` cannot use the arguments. It is an error when no step is allowed. |
| `[always body1 body2 ...]` | The last clause of `do-steps`, which may be left out. It runs before the first step and after each, and fails when it returns `#f`. |
| `(draw generator)` | Draws a value, in a body or in a generator. |
| `(assume test)` | Skips the case unless `test` is true. A property fails when it has skipped ten times its number of cases. |
| `(after-case thunk)` | Calls `thunk` when the case has ended, the newest first. |

A generator is a procedure of no arguments that calls `draw`. Scheme may evaluate the arguments of a call in any order, so put several `draw`s in `let*`, or use `tuple`.

| Generator | Draws |
|---|---|
| `(integer-in low high)` | an exact integer, both ends included; small ones and the ends are common |
| `boolean` | `#t` or `#f` |
| `char`, `(char-in low high)` | a character: any, but mostly printable ASCII and some that programs mishandle; or one in a range |
| `(string-of generator low high)`, `(list-of generator low high)` | a string or a list of `low` to `high` elements |
| `(constant value)` | `value` |
| `(element-of items)` | an element of a list or vector |
| `(one-of generator1 generator2 ...)` | from one of the generators |
| `(weighted (cons weight generator) ...)` | from one of them, in proportion to the weights |
| `(tuple generator ...)` | a list of one value from each generator, drawn in order; `(list (draw a) (draw b))` may draw `b` first |
| `(mapped procedure generator)` | `procedure` of what `generator` draws |
| `(such-that predicate generator)` | a value for which `predicate` is true; skips the case after 100 tries |

`element-of`, `one-of` and `weighted` shrink to the first item that still fails, so put the simplest first. The first 32 are tried one by one. In a longer list the rest are tried by halves, so an earlier one that fails can be missed.

Give a recursive generator a depth, and draw through `weighted` or `one-of` at the last depth too, or a branch cannot shrink into its place:

```scheme
(define (tree depth)
  (weighted (cons 1 (integer-in -9 9))
            (cons (if (= depth 0) 0 1)
                  (list-of (lambda () (draw (tree (- depth 1)))) 0 4))))
```

| Setting | What it is |
|---|---|
| `property-cases`, `property-seed` | Thread parameters: the number of cases, 100, and the seed, 1. |
| `CHECK_SEED` | Environment variable: a seed for every property in the process, or `random` for a new one. |
| `CHECK_CASE` | Environment variable: the one case that every property runs. |

## Limits

- A case fails when it draws more than 1,000,000 values.
- Shrinking stops after 2,000 runs, 20,000 candidates or 10 seconds, and the report says so.
- Only the thread that runs the property can draw. A check that fails in another thread counts when the body waits for it; a raise there does not.
- A body that jumps out of `check-property` ends the property without a word, even after a failed check when the property is inside another. `after-case` then does nothing, nor does it when a condition that is not an error passes through.
- A property tells raises apart by their place, and code compiled with `(debug-level 2)` gives exact places, so it shrinks better.

## Building

It needs threaded Chez Scheme 10.4.1, and chez-test beside it.

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps test
```

Programs import `(property)` with chez-test's folders and `/path/to/chez-property/src::/path/to/chez-property/build/o2/src` in `--libdirs`.
