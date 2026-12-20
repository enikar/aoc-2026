#lang racket
;; provide allows to use procedures in the REPL, though it's not the main
;; usage.
;; Then, we can do:
;; $ racket -i
;; > (require "rkday1.rkt")
;; > (rkday1-main)
;; etc…

(provide
 read-datas
 build-assocs
 keys
 insert
 isort
 butlast
 solve
 product
 display-solution
 rkday1-main)

;; (define (read-datas filename)
;;   (letrec ([readlines
;;             (lambda(io)
;;               (let ((line (read-line io)))
;;                 (if (eof-object? line)
;;                     '()
;;                     (cons (string->number line)
;;                           (readlines io)))))])
;;   (call-with-input-file filename readlines)))

;; Better definition using a list comprehension and in-lines to read all
;; lines from the file.
(define (read-datas filename)
  "Returns of list of numbers read from `filename'."
  (let ([readlines
         (lambda(io)
           (for/list ([line (in-lines io)])
             (string->number line)))])
    (call-with-input-file filename readlines)))

;; (define (build-assocs ints)
;;   (let ((build
;;          (lambda(key als)
;;            (let ((v (dict-ref als key 0)))
;;              (dict-set als key (+ 1 v))))))
;;     (foldl build '() ints)))

;; Alternative definition using a fold comprehension.
(define (build-assocs ints)
  "Builds an associations list from a list of integer such as integers
are keys, and the values of each association is its frequency."
  (for/fold ([assocs '()])
            ([key (in-list ints)])
    (dict-set assocs
              key
              (+ 1 (dict-ref assocs key 0)))))

(define (insert elt ls)
  "Insert `elt' is the sorted association list `ls'.
`elt' is a cons of an integer an its frequency.
`ls' is an association list sorted by frequency."
  (if (null? ls)
      (cons elt '())
      (let* ((h (car ls))
             (fh (cdr h))
             (fe (cdr elt)))
        (if (fe . < . fh)
            (cons elt ls)
            (cons h (insert elt (cdr ls)))))))

(define (isort ls)
  "An insert sort."
  (foldl insert '() ls))

(define (keys ls)
  "returns list of keys of an association list."
  (map car ls))

(define (butlast ls)
  "Returns all elements of `ls' but the last."
  (if (null? (cdr ls))
      '()
      (cons (car ls) (butlast (cdr ls)))))

(define (solve ls)
  "Returns the values solution for Part2 and Part1."
  (let ((start (isort (take ls 3))))
    (let loop ((ls (drop ls 3)) (tips (cons start start)))
      (if (null? ls)
          (values (keys (car tips)) (keys (cdr tips)))
          (let* ((tops (cdr tips))
                 (bots (car tips))
                 (ft (cdar tops))
                 (fb (cdr (last bots)))
                 (elt (car ls))
                 (fe (cdr elt)))
            (loop (cdr ls)
                  (cond
                    ((fe . < . fb) (cons (insert elt (butlast bots))
                                         tops))
                    ((fe . > . ft) (cons bots
                                         (insert elt (cdr tops))))
                    (else tips))))))))

(define (product ls)
  "Return the product of the numbers in `ls', provided
`ls' is a list of numbers."
  (for/product ([i ls]) i))

(define (display-solution part sol)
  "Displays `sol' for `part'."
  (display (format "~a: ~a~%" part sol)))

(define (rkday1-main)
  "Drives the program."
  (let-values ([(bots tops) (solve
                             (build-assocs
                              (read-datas "day1.txt")))])
    (display-solution "Part1" (product tops))
    (display-solution "Part2" (product bots))))

(rkday1-main)
