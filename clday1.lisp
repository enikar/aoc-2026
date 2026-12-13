;; AoC 2026 day 1
(defpackage :clday1
  (:use :common-lisp)
  (:export
   #:read-datas
   #:build-assocs
   #:insert
   #:solve
   #:product
   #:main))

(in-package :clday1)

(defun read-datas (filename)
  "Returns the list of ints read from filename"
  (with-open-file (stream filename)
    (loop for line = (read-line stream nil)
          while line collect (parse-integer line))))

(defun build-assocs (ints)
  "Build an associations list of integers with their frequency."
  (labels ((build (ls elt)
                 (if (null ls)
                     (list (cons elt 1))
                     (let ((h (car ls)))
                       (if (= (car h) elt)
                           (cons (cons elt (1+ (cdr h)))
                                 (cdr ls))
                           (cons h (build (cdr ls) elt)))))))
    (reduce #'build ints :initial-value '())))

(defun insert (ls elt)
  "Inserts `elt' (which is a cons of an integer and frequency) into
the list `ls' such as ls is sorted by frequency."
  (if (null ls)
      (cons elt ls)
      (let* ((h (car ls))
             (fh (cdr h))
             (fe (cdr elt)))
        (cond
          ((> fe fh) (cons h (insert (cdr ls) elt)))
          ((= fe fh) (cons h (cons elt (cdr ls))))
          (T (cons elt (cons h (cdr ls))))))))

(defmacro take (n ls0)
  "Returns a new list of the first `n' element of the list `ls0'."
  `(subseq ,ls0 0 ,n))

(defmacro drop (n ls0)
  "Return a new list with the first `n' elements of the list `ls0'."
  `(subseq ,ls0 ,n))

(defun solve (ls)
  "Build a cons of two list solutions to part1 and part2."
  (flet ((isort (ls) (reduce #'insert ls :initial-value '()))
         (keys (xs) (mapcar #'car xs))
         (next (tips elt)
           (let* ((tops (cdr tips))
                  (bots (car tips))
                  (ft (cdar tops))
                  (fb (cdar (last bots)))
                  (fe (cdr elt)))
             (cond
               ((< fe fb) (cons (insert (butlast bots) elt)
                                tops))
               ((> fe ft) (cons bots
                                (insert (cdr tops) elt)))
               (T tips)))))
    (let* ((start (isort (take 3 ls)))
           (tips (reduce
                  #'next
                  (drop 3 ls)
                  :initial-value (cons start start))))
      (cons (keys (car tips)) (keys (cdr tips))))))

(defmacro product (ls)
  "Returns the product of the number in `ls'."
  `(apply #'* ,ls))

(defun show-solution (part sol)
  "Prints the solutions for `part'."
  (format T "~A: ~d~%" part sol))

(defun main ()
  (let* ((assocs (build-assocs (read-datas "day1.txt")))
         (sol (solve assocs)))
    (show-solution "Part1" (product (cdr sol)))
    (show-solution "Part2" (product (car sol)))))
