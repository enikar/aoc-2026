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
    (loop :for line = (read-line stream nil)
          :while line :collect (parse-integer line))))

;; (defun build-assocs (ints)
;;   "Build an associations list of integers with their frequency."
;;   (labels ((build (ls elt)
;;                  (if (null ls)
;;                      (list (cons elt 1))
;;                      (let ((h (car ls)))
;;                        (if (= (car h) elt)
;;                            (cons (cons elt (1+ (cdr h)))
;;                                  (cdr ls))
;;                            (cons h (build (cdr ls) elt)))))))
;;     (reduce #'build ints :initial-value '())))

;; Rewrite without labels.
;; (defun build-assocs (ints)
;;   "Build an associations list of integers with their frequency."
;;   (flet ((build (als key)
;;            (if (assoc key als)
;;                (progn
;;                  (incf (cdr (assoc key als)))
;;                  als)
;;                (cons `(,key . 1) als))))
;;     (reduce #'build ints :initial-value '())))

;; Now we can rewrite build-assocs with dolist, it'll be faster.
(defun build-assocs (ints)
  "Build an associations list of integers with their frequency."
  (declare (list ints))
  (let ((assocs '()))
    (dolist (key ints assocs)
      (if (assoc key assocs)
          (incf (cdr (assoc key assocs)))
          (setq assocs (cons `(,key . 1) assocs))))))

;; Maybe rewrite insert with loop.
(defun insert (ls elt)
  "Inserts `elt' (which is a cons of an integer and its frequency) into
the list `ls' such as ls is sorted by frequency."
  (declare ((cons fixnum fixnum) elt)
           (list ls))
  (if (null ls)
      (cons elt ls)
      (let ((h (car ls)))
        (if (< (cdr elt) (cdr h))
            (cons elt ls)
            (cons h (insert (cdr ls) elt))))))

(defun take (n ls)
  "Returns a new list of the first `n' element of the list `ls0'."
  (declare (list ls) (fixnum n))
  (subseq ls 0 n))

(defun drop (n ls)
  "Return a new list with the first `n' elements of the list `ls0'."
  (declare (list ls) (fixnum n))
  (subseq ls n))

;; (defun solve (ls)
;;   "Build a cons of two list solutions to part1 and part2."
;;   (flet ((isort (ls) (reduce #'insert ls :initial-value '()))
;;          (keys (xs) (mapcar #'car xs))
;;          (next (tips elt)
;;            (let* ((tops (cdr tips))
;;                   (bots (car tips))
;;                   (ft (cdar tops))
;;                   (fb (cdar (last bots)))
;;                   (fe (cdr elt)))
;;              (cond
;;                ((< fe fb) (cons (insert (butlast bots) elt)
;;                                 tops))
;;                ((> fe ft) (cons bots
;;                                 (insert (cdr tops) elt)))
;;                (T tips)))))
;;     (let* ((start (isort (take 3 ls)))
;;            (tips (reduce
;;                   #'next
;;                   (drop 3 ls)
;;                   :initial-value (cons start start))))
;;       (cons (keys (car tips)) (keys (cdr tips))))))

;; rewrite solve using dolist!
(defun solve(ls)
  "Build a cons of two list solutions to part1 and part2."
  (declare (optimize (speed 3)))
  (flet ((isort (ls) (reduce #'insert ls :initial-value '()))
         (keys (ls) (mapcar #'car ls)))
    (let* ((start (isort (take 3 ls)))
           (tips (cons start start))
           (tips (dolist (elt (drop 3 ls) tips)
                   (let* ((tops (cdr tips))
                          (bots (car tips))
                          (ft (cdar tops))
                          (fb (cdar (last bots)))
                          (fe (cdr elt)))
                     (cond
                       ((< fe fb)
                        (setf (car tips) (insert (butlast bots) elt)))
                       ((> fe ft)
                        (setf (cdr tips) (insert (cdr tops) elt))))))))
      (values (keys (car tips)) (keys (cdr tips))))))

(defun product (ls)
  "Returns the product of the numbers in `ls'."
  (apply #'* ls))

(defun show-solution (part sol)
  "Prints the solutions for `part'."
  (format T "~A: ~d~%" part sol))

(defun main ()
  (let ((assocs (build-assocs (read-datas "day1.txt"))))
    (multiple-value-bind (bots tops) (solve assocs)
      (show-solution "Part1" (product tops))
      (show-solution "Part2" (product bots)))))
