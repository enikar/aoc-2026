;; AoC 2026 day1 in emacs lisp -*- lexical-binding: t -*-

;; usage: M-x ielm
;; ELISP> (load-file "elday1.el")
;; t
;; ELISP> (aoc-d1-main)

;; Now, we should write an iterative version, using cl-loop.
(require 'cl-lib)

;; well, we abuse of recursion, so…
(setq max-lisp-eval-depth 4000)

(defun read-file-content (fname)
  "Returns the whole content of the file `fname' as a string."
  (with-temp-buffer
    (insert-file-contents fname)
    (buffer-substring-no-properties
     (point-min)
     (point-max))))

;; (defun aoc-d1-build-assocs (ints)
;;   "Builds the initial association list. Each cons is an integer and its
;; frequency in the list `ints'"
;;   (cl-labels ((build (ls elt)
;;                       (if (null ls)
;;                           (list (cons elt 1))
;;                         (let ((h (car ls)))
;;                           (if (= (car h) elt)
;;                               (cons (cons elt (+ 1 (cdr h)))
;;                                     (cdr ls))
;;                             (cons h (build (cdr ls) elt)))))))
;;     (cl-reduce #'build ints :initial-value '())))

;; So, we removed cl-labels, now we can remove cl-reduce, at least here.
;; (defun aoc-d1-build-assocs (ints)
;;   "Builds the initial association list. Each cons is an integer and its
;; frequency in the list `ints'"
;;   (cl-flet ((build (als elt)
;;               (incf (alist-get elt als 0))
;;               als))
;;     (cl-reduce #'build ints :initial-value '())))

(defun aoc-d1-build-assocs (ints)
  "Builds the initial association list. Each cons is an integer and its
frequency in the list `ints'"
  (let ((assocs '()))
    (dolist (key ints assocs)
      (incf (alist-get key assocs 0)))))

(defun aoc-d1-insert (ls elt)
  "Insert `elt' in the list `ls'.
Each element of `ls' is a pair of an integer and its frequency.
We assume `ls' is sorted by frequencies.
`elt' is a pair of an integer and its frequency"
  (if (null ls)
      (cons elt '())
    (let ((h (car ls)))
      (if (> (cdr elt) (cdr h))
          (cons h (aoc-d1-insert (cdr ls) elt))
        (cons elt (cons h (cdr ls)))))))


(defun aoc-d1-solve (ls)
  "Build a cons of two list. The car is the three least frequent numbers.
The cdr is the three most frequent numbers."
  (cl-flet ((my/sort (ls) (cl-reduce #'aoc-d1-insert ls :initial-value '()))
            (keys (xs) (mapcar #'car xs))
            (next (tips elt)
                  (let* ((tops (cdr tips))
                         (bots (car tips))
                         (ft (cdar tops))
                         (fb (cdar (last bots)))
                         (fe (cdr elt)))
                    (cond
                     ((< fe fb) (cons (aoc-d1-insert (butlast bots) elt)
                                    tops))
                     ((> fe ft) (cons bots
                                    (aoc-d1-insert (drop 1 tops) elt)))
                     (t tips)))))
    (let* ((start (my/sort (take 3 ls)))
           (tips0 (cl-reduce
                   #'next
                   (drop 3 ls)
                   :initial-value (cons start start))))
      `(,(keys (car tips0)) . ,(keys (cdr tips0))))))

(defun aoc-d1-read-datas (filename)
  (let ((datas (string-lines (read-file-content filename) t)))
    (aoc-d1-build-assocs (mapcar #'string-to-number datas))))

(defsubst product (ls)
  (apply #'* ls))

(defun aoc-d1-main ()
  (let* ((assocs (aoc-d1-read-datas "day1.txt"))
         (sol (aoc-d1-solve assocs))
         (p1 (product (cdr sol)))
         (p2 (product (car sol))))
    (message "%s" (format "%s: %d\n%s: %d" "Part1" p1 "Part2" p2))))
