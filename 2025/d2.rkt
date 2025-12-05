#lang racket/base

(with-input-from-file "input-2.txt"
  (lambda ()
    (for ([l (in-lines)])
      ((iterate-through-range l)))))

(define (iterate-through-range str)
  (define range (extract-range str))
  (build-list (- (second range) (first range))
              (λ (x) (+ x (first range)))))

(define (is-invalid? num)
  (define str (number->string num))
  (define str-len (string-length str))
  (cond [(not (even? str-len)) #f]
        [(string=? (substring str 0 (/ str-len 2)) (substring str (/ str-len 2) str-len]
        [])

(define (extract-range str)
  (map (string-split str "-") (λ (x) (string->number x))))