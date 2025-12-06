#lang racket/base

(require racket/list
         racket/string)

(define-struct max-digit (val occ index))

(define (index-of-max str)
  (define lods (filter number? (map (λ (x) (string->number x)) (string-split str ""))))
  (find-max 0 lods (make-max-digit 0 0 0)))

(define (find-max curr-index lods max-d)
  (cond [(empty? lods) max-d]
        [(= (car lods) (max-digit-val max-d) 9) (make-max-digit 9 2 (max-digit-index max-d))]
        [(= (car lods) (max-digit-val max-d)) (find-max (add1 curr-index)
                                                        (cdr lods)
                                                        (make-max-digit (max-digit-val max-d)
                                                                        (add1 (max-digit-occ max-d))
                                                                        (max-digit-index max-d)))]
        [(> (car lods) (max-digit-val max-d)) (find-max (add1 curr-index)
                                                        (cdr lods)
                                                        (make-max-digit (car lods)
                                                                        0
                                                                        curr-index))]
        [#t (find-max (add1 curr-index) (cdr lods) max-d)]))

(define (create-index-from-x str x)
  (define last-index (sub1 (string-length str)))
  (if (= last-index x) '()
      (build-list (- last-index x)
                  (λ (i) (cons x (+ i (add1 x)))))))

(define (create-all-indices str)
  (define mx (index-of-max str))
  (cond [(<= 2 (max-digit-occ mx)) (list (list (cons (max-digit-index mx) (max-digit-index mx))))]
        [(= (sub1 (string-length str)) (max-digit-index mx))
         (build-list (string-length str)
                     (λ (x)
                       (create-index-from-x str x)))]
        [#t (build-list (- (string-length str) (max-digit-index mx))
                        (λ (x)
                          (create-index-from-x str (+ (max-digit-index mx) x))))]))

(define (get-num str index)
  (string->number (string-append (substring str (car index) (add1 (car index)))
                                 (substring str (cdr index) (add1 (cdr index))))))

(define (get-nums str indices)
  (map (λ (index)
         (get-num str index))
       indices))

(define (get-combos str)
  (define indices (foldr (λ (l r) (append l r)) '() (create-all-indices str)))
  (get-nums str indices))

(define (find-max-combo str)
  (define combos (get-combos str))
  (foldr (λ (l r) (max l r)) 0 combos))

(define result 0)
(with-input-from-file "d3.txt"
  (λ ()
    (for ([l (in-lines)])
      (set! result (+ result (find-max-combo l))))))

result