#lang racket/base
(require racket/string)

(define current-spot 50)
(define num-zeros 0)



(define (extract-val str)
  (define first-char (substring str 0 1))
  (define num (string->number (substring str 1)))
  (if (string=? "L" first-char)
      (- num)
      num))

;; 1st Star
(with-input-from-file "input.txt"
  (lambda ()
    (for ([l (in-lines)])
      (define new-spot (+ current-spot (extract-val l)))
      (define final-spot (modulo new-spot 100))
      (set! current-spot final-spot)
      (println current-spot)
      (when (not (= new-spot final-spot)) (set! num-zeros (add1 num-zeros))))))

current-spot
num-zeros

;; 2nd Star: WIP
(with-input-from-file "input.txt"
  (lambda ()
    (for ([l (in-lines)])
      (define num (extract-val l))
      (define new-spot (+ current-spot num))
      (define final-spot (modulo new-spot 100))
      (set! current-spot final-spot)
      (println current-spot)
      (when (or (zero? final-spot) (not (= new-spot final-spot))) (set! num-zeros (add1 num-zeros)))
      (when (not (= new-spot final-spot)) (set! num-zeros (+ num-zeros (max 0 (sub1 (floor (/ (abs num) 100)))))))
            (when (= new-spot final-spot) (set! num-zeros (+ num-zeros (max 0 (floor (/ (abs num) 100))))))

      )))