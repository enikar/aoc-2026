#! /usr/bin/guile \
-e main -s
!#
;; AoC 2026 day1.
;; Usage: guile -e main day1.scm

;; with emacs with geiser:
;; M-x run-geiser
;; Then in this buffer: C-x C-l to load this file in the guile session.
;; In the guile session:
;; scheme@(guile-user)> (main "")
;; main expects at least one argument.

;; for get-line
(use-modules (ice-9 textual-ports))

;; for take and fold
;; NOTE: take arguments are reversed compare to haskell
;;       fold combine function arguments are reversed compare to haskell foldl
;; (use-modules (srfi srfi-1)
;;              (sfri srfi-13))
(require-extension (srfi 1))

(define (read-datas filename)
  "Returns a list of integer reads from `filename'."
  (letrec ((read-lines
            (lambda(port)
              (let ((line (get-line port)))
                (if (eof-object? line)
                    '()
                    (cons (string->number line)
                          (read-lines port)))))))
    (call-with-input-file filename read-lines)))


(define (tally ls)
  "Build a hash-table from the values in `ls' such as each different
value is a key associated with its frequency."
  (let ((insert
         (lambda(elt table)
           (let ((val (hashq-ref table elt 0)))
             (hashq-set! table elt (1+ val))
             table))))
    (fold insert (make-hash-table 500) ls)))

(define (by-frequency hs)
  "Returns the associations list that correponds to the hash table `hs'
sorted by cdr of each assoc."
  (let ((assocs (hash-map->list cons (tally hs)))
        (by-freq (lambda(x y)(< (cdr x) (cdr y))))
        (keys (lambda(xs) (map car xs))))
     (keys (sort assocs by-freq))))

(define (product ls)
  "Computes the product of the `ls' numbers."
  (apply * ls))

(define (display-solution part sol)
  "Displays a solution."
    (format #t "~a: ~a~%" part sol))

(define (main arguments)
  (let ((sorted (by-frequency (read-datas "day1.txt"))))
    (display-solution "Part1" (product (take (reverse sorted) 3)))
    (display-solution "Part2" (product (take sorted 3)))))
