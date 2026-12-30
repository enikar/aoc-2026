#lang racket

(require (only-in racket/hash hash-filter)
         (only-in srfi/1 drop-while))


(define (read-board filename)
  "Reads and parses the board from the file."
  (let ([make-board
         (lambda(io)
           (for/hasheq
            ([line (in-lines io)]
             ;; We don't know the number of lines.
             ;; A generator is perfect, here.
             ;; [y (in-generator (let loop ([v 0])
             ;;                    (yield v)
             ;;                    (loop (add1 v))))])
             ;; but there is in-naturals
             [y (in-naturals)])
             ;; Reads the `line' number `y'
             (let ([xs (for/list ([c (in-string line)]
                                  [x  (in-naturals)]
                                  ;; we only keep coordinate of
                                  ;; # character
                                   #:when (char=? c #\#))
                         x)])
               (values y xs))))])

    (hash-filter (call-with-input-file filename make-board)
                 (lambda(_ ls) (not (null? ls))))))

;; We use a struct point as a point or a vector.
;; Point versus vector is just a question of point of view.
(struct point (abs ord))

(define (on-board? board p)
  "Is `p' in the `board'?"
  (let ([y (point-ord p)])
    (and (dict-has-key? board y)
         (memq (point-abs p) (dict-ref board y)))))

;; Two vector are orthogonal if the scalar product is zero.
;; This is the case for (point x y) and (point (- y) x)
;; The scalar product is (+ (* x (- y) (* y x)) which is equal to zero.
(define (perp v)
  "Computes the vector perpendicular to `v', counter clock wise."
  (let ([x (point-abs v)]
        [y (point-ord v)])
    (point (- y) x)))

;; vec is just a subtraction of coordinates.
(define (vec p1 p2)
  "Computes the vector from `p1' to `p2'."
  (let ([x1 (point-abs p1)]
        [y1 (point-ord p1)]
        [x2 (point-abs p2)]
        [y2 (point-ord p2)])
    (point (- x2 x1) (- y2 y1))))

;; translate is just and addition of coordinates.
(define (translate p v)
  "Translates the point `p' by the vector `v'."
 (let ([xp (point-abs p)]
       [yp (point-ord p)]
       [xv (point-abs v)]
       [yv (point-ord v)])
   (point (+ xp xv) (+ yp yv))))

;; A drop-while version that produces a stream.
;; It's really slower than (in-list (drop-while…))
;; that needs srfi/41 for list->stream
;; Else it's easy to define this procedure.
;; (define (in-drop-while pred lst)
;;   (if (null? lst)
;;       empty-stream
;;         (if (pred (car ls))
;;             (in-drop-while pred (cdr lst))
;;             (list->stream lst))))

;; There is another option, using a generator… but for now in-list does
;; the job. But it is useless, list are sequence and can be use as stream.
;; (define (in-drop-while pred lst)
;;   (in-list (drop-while pred lst)))


;; We have to count squares such as sides of each square are
;; either in a line, either in a column.
(define (part1 board)
  "Solves the part one."
  (for/sum ([y0 (in-list (hash-keys board #t))])
    (let ([xs (dict-ref board y0)])
      (for*/sum ([x0 (in-list xs)]
                 ;; keep only columns where x > x0
                 ;; column numbers are sorted so
                 ;; We replace filter with drop-while.
                 ;; [x (in-list (filter ((curry <) x0)
                 ;;                     xs))]
                 ;; so we drop all columns x where  x0 >= x
                 [x (drop-while ((curry >=) x0)
                                xs)])
        ;; the points (point x0 y0) and (point x y0) are in the board.
        (let ([y (+ y0 (- x x0))])
          (let ([line (dict-ref board y #f)])
            ;; we check if (point x0 y) and (point x y) are in the board.
            (if (and line
                     (memq x0 line)
                     (memq x line))
                1
                0)))))))

;; This time we count squares which sides are not in a line or
;; a column.
(define (part2 board)
  "Solves the part two."
  (let ([yxss (hash->list board #t)]
        [on-board? ((curry on-board?) board)])
    ;; each yxs0 is a list, the first element (car) is the line number,
    ;; the rest (cdr) are the column numbers of #\# in this line.
    (for/sum ([yxs0 (in-list yxss)])
      (let ([y0 (car yxs0)])
        (for*/sum ([x0 (in-list (cdr yxs0))]
                   ;; keep only lines where y > y0:
                   ;; That is, drop all lines where y0 >= y
                   [yxs (drop-while (compose1
                                     ((curry >=) y0)
                                     car)
                                    yxss)])
                   ;; on these lines keep only columns where x > x0
                   ;; That is, drop all columns where x0 >= x
          (for/sum ([x (drop-while ((curry >=) x0) (cdr yxs))])
            (let* ([y (car yxs)] ;; get the line number
                   [p0 (point x0 y0)]
                   [p (point x y)]
                   ;; computes the orthogonal vector to (vec p p0) and
                   ;; with the same magnitude.
                   [v (perp (vec p p0))]
                   ;; so (p0,p,p1,p2) shapes a square.
                   [p1 (translate p0 v)]
                   [p2 (translate p v)])
              ;; p0 and p are in board, is it the case for p1 and p2?
              (if (and (on-board? p1)
                       (on-board? p2))
                  1
                  0))))))))

(define (display-solution part sol)
  "Displays `sol' for `part'."
  (display (format "~a: ~a~%" part sol)))

(define (rkday3-main)
  (let* ([board (read-board "day3.txt")]
         [p1 (part1 board)])
    (display-solution "Part1" p1)
    (display-solution "Part2" (+ p1 (part2 board)))))

(module+ main
  (rkday3-main))
