#lang racket
;; to easily play defined procedures in racket REPL.
;; With emacs, there is no issue with that, we just use
;; M-x racket-run-and-switch-to-repl
;; But when use from the cli (racket -i) this is the way to follow.
(provide
  read-datas
  build-assocs
  keys
  product
  display-solution
  rkday1-hash-table-main)

;; (define (read-datas filename)
;;   (letrec ([readlines
;;             (lambda(io)
;;               (let ((line (read-line io)))
;;                 (if (eof-object? line)
;;                     '()
;;                     (cons (string->number line)
;;                           (readlines io)))))])
;;     (call-with-input-file filename readlines)))

;; Better definition using a list comprehension and in-lines to read all
;; lines from the file.
(define (read-datas filename)
  "Returns of list of numbers read from `filename'."
  (let ([readlines
         (lambda(io)
           (for/list ([line (in-lines io)])
             (string->number line)))])
    (call-with-input-file filename readlines)))

;; Builds an association list of integers as key mapped
;; to their frequency
;; (define (build-assocs ints)
;;   (let loop ([hints (make-immutable-hasheq)]
;;              [ints ints])
;;     (if (null? ints)
;;         (hash->list hints)
;;         (let* ([key (car ints)]
;;                [v (dict-ref hints key 0)] )
;;           (loop (dict-set hints key (+ 1 v))
;;                 (cdr ints))))))

;; It's better to use foldl than a named loop.
;; (define (build-assocs ints)
;;   (let ([build
;;          (lambda(key hints)
;;            (let ([v (dict-ref hints key 0)])
;;              (dict-set hints key (+ 1 v))))])
;;     (hash->list (foldl build (make-immutable-hasheq) ints))))

;; it's even better to use a fold comprehension
(define (build-assocs ints)
  "Builds an association list of integers as key mapped to their frequency."
  (hash->list
   (for/fold
       ([h (make-immutable-hasheq)]) ; accumulator
       ([key (in-list ints)]) ; values we iterate on
     (let ([v (dict-ref h key 0)])
       (dict-set h key (+ v 1))))))

(define (keys ls)
  "Builds the list of all keys of an association list."
  (map car ls))

(define (partx ls)
  "Computes the product of the first three elements of a list of numbers."
  ;;(for/product ([i (take ls 3)]) i))
  (foldl * 1 (take ls 3)))

(define (display-solution part sol)
  "Displays `sol' for `part'"
  (display (format "~a: ~a~%" part sol)))

(define (main)
  (let* ([assocs (build-assocs (read-datas "day1.txt"))]
         [by-frequency (keys (sort assocs #:key cdr #:cache-keys? #t <))])
    (display-solution "Part1" (partx (reverse by-frequency)))
    (display-solution "Part2" (partx by-frequency))))

(main)
