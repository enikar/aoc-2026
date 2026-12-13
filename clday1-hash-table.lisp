;; AoC 2026 day 1

(defpackage :clday1
  (:use :common-lisp)
  (:export
   #:read-datas
   #:hash-table-assocs
   #:hash-table-update-with
   #:build-assocs
   #:take
   #:product
   #:keys
   #:main))

(in-package :clday1)

(defun read-datas (filename)
  "Returns the list of ints read from filename"
  (with-open-file (stream filename)
    (loop for line = (read-line stream nil)
          while line collect (parse-integer line))))

(defun hash-table-assocs (table)
  "Returns the association list of all elements in `table'."
  (loop for key being the hash-keys in table using (hash-value val)
        collect (cons key val)))

(defun build-assocs (ints)
  "Builds the association list of cons of integers an their frequency."
  (let ((hints (make-hash-table)))
    (hash-table-assocs
     (dolist (key ints hints)
       ;; gethash return a setf able place and take a default value
       ;; in case the key doesn't exist. Then, we just use 0 as default
       ;; value, and increment the value at key with incf.
       (incf (gethash key hints 0))))))

(defmacro product (ls)
  "Returns the product of number in `ls'."
  `(apply #'* ,ls))

(defmacro take (n ls0)
  "Returns a new list with the `n' first elements of `ls0'."
  `(subseq ,ls0 0 ,n))

;; (defmacro drop (n ls0)
;;   `(subseq ,ls0 n))

(defun keys (assocs)
  "Returns the list of all key in the association list `assocs'."
  (loop for (val nil) in assocs
        collect val))

(defun print-solution (part sol)
  "Prints the solution for `part'."
  (format T "~A: ~d~%" part sol))

(defun main ()
  (let* ((assocs (build-assocs (read-datas "day1.txt")))
         (sorted (keys (stable-sort assocs #'< :key #'cdr))))
    (print-solution "Part1" (product (take 3 (reverse sorted))))
    (print-solution "Part2" (product (take 3 sorted)))))
