#lang racket/base
(require racket/list
         racket/string
         racket/math)

(define invalid-ids 0)

(define (iterate-through-range str)
  (define range (extract-range str))
  (define ids (build-list (- (second range) (first range))
                          (λ (x) (+ x (first range)))))
  (for ([id ids])
    (when (is-invalid? id) (set! invalid-ids (+ id invalid-ids)))))

(define (is-invalid? num)
  (define str (number->string num))
  (define str-len (string-length str))
  (and (even? str-len)
       (string=? (substring str 0 (/ str-len 2)) (substring str (/ str-len 2) str-len)) #t))

(define (extract-range str)
  (map (λ (x) (string->number x)) (string-split str "-")))

#;(with-input-from-file "input-2.txt"
    (lambda ()
      (for ([t (in-lines)])
        (for ([l (string-split t ",")])
          (iterate-through-range l)))))
;; Part 2
(define pattern-ids 0)

(define (string-mult str num)
  (if (<= num 1)
      str
      (string-append str (string-mult str (sub1 num)))))

(define (gen-pattern str str-len num)
  (string-mult  (substring str 0 num) (exact-floor (/ str-len num))))


(define (is-patterned? num)
  (let/ec return
    (when (< num 10) (return #f))
    (define str (number->string num))
    (define str-len (string-length str))
    (define choices (build-list (exact-ceiling (/ str-len 2)) (λ (x) (add1 x))))
    (define patterns (map (λ (x)
                            (gen-pattern str str-len x))
                          choices))
    (define matched-patterns (filter (λ (x) (string=? str x)) patterns))
    (when (not (empty? matched-patterns)) (println matched-patterns))
    (not (empty? matched-patterns))))

(define (iterate-through-range-patterns str)
  (define range (extract-range str))
  (define ids (build-list (- (add1 (second range)) (first range))
                          (λ (x) (+ x (first range)))))
  (for ([id ids])
    (when (is-patterned? id) (set! pattern-ids (+ id pattern-ids)))))

(with-input-from-file "input-2.txt"
  (lambda ()
    (for ([t (in-lines)])
      (for ([l (string-split t ",")])
        (iterate-through-range-patterns l)))))


