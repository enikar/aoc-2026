;; AoC 2026 day1 -*- lexical-binding: t -*-
;; usage: M-x ielm
;; ELISP> (load-file "elday1-hash-table.el")
;; t
;; ELISP> (aoc-d1-main)

(require 'cl-lib)

(defun read-file-content (fname)
  "Returns the whole content of the file `fname' as a string."
  (with-temp-buffer
    (insert-file-contents fname)
    (buffer-substring-no-properties
     (point-min)
     (point-max))))

(defun hash-table-assocs (table)
  "Returns the association list from a hash table."
  (cl-loop for key being the hash-keys in table using (hash-value val)
        collect (cons key val)))

(defun aoc-d1-build-assocs (ints)
  "Builds an association list from the list `ints'.
Each cons is formed by a value of an int and its frequency."
  (let ((hints (make-hash-table)))
    (hash-table-assocs
     (dolist (key ints hints)
       ;; As in common lisp gethash is a setf-able place and
       ;; take a default value in case the key doesn't exist.
       ;; Then we just use 0 as the default and increment the
       ;; value at key with incf.
       (incf (gethash key hints 0))))))

(defun aoc-d1-read-datas (filename)
  "Returns the datas read from `filename', formated as an association list."
  (let ((datas (string-lines (read-file-content filename) t)))
    (aoc-d1-build-assocs (mapcar #'string-to-number datas))))

(defsubst product (ls)
  "Returns the product of the numbers in the list."
  (apply #'* ls))

(defun aoc-d1-main ()
  (let* ((assocs (aoc-d1-read-datas "day1.txt"))
         (sorted (mapcar #'car (sort assocs :key #'cdr)))
         (p1 (product (take 3 (reverse sorted))))
         (p2 (product (take 3 sorted))))
    (message "%s" (format "%s: %d\n%s: %d" "Part1" p1 "Part2" p2))))
