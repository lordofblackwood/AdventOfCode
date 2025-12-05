#lang racket

(define (import-nums filename)
  (with-input-from-file filename
    (lambda ()
      (for/list ([line (in-lines)])
        (map string->number (string-split line))))))

(define sorted-lists (import-nums "day1.txt"))

sorted-lists
