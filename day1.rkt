#lang racket
(require threading)

;; Read the puzzle input; each elf's calorie list is separated by a blank line.
(define inp (file->lines "./input-day1-1.txt"))

;; Split a list into sublists every time the marker `elem` appears.
;; For the Day 1 input this chunks the calorie values by elf.
(define (partition-on lst elem)
  (define pred (lambda (x) (not (equal? x elem))))
  (cond
    ((not (member elem lst)) (cons lst null))
    ((null? (cdr lst)) null)
    (else (cons (takef lst pred)
                (partition-on (cdr (dropf lst pred))
                              elem)))))

;; Recursively map a procedure over every leaf of a tree structure.
;; This lets us transform nested lists without worrying about shape.
(define (tree-map proc tree)
  (cond ((null? tree) null)
        ((pair? tree)
         (cons
          (tree-map proc (car tree))
          (tree-map proc (cdr tree))))
        (else (proc tree))))

(~>> inp
     (partition-on _ "")                        ; group the raw strings by elf
     (tree-map string->number)                  ; convert calorie strings to numbers
     (map (lambda (x) (foldl + 0 x)))           ; sum each elf's calories
     (apply max))                               ; choose the highest calorie count
