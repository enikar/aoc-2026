;; AoC 2026 Day 3
#lang typed/racket ;;#:no-optimize

(define-type Line (Listof Integer))
(define-type Board (Immutable-HashTable Integer Line))
(define-type BoardL (Listof Line))

;; hum… it's difficult to declare a general type for hash-filter.
;; Fortunately, I don't need this procedure with a different type.
(require/typed
    racket/hash
  [hash-filter (Board (-> Integer Line Boolean) -> Board)])

;; Finaly I got a success! To be general, I filter out
;; line with no # characters, even it is useless since
;; there is no such lines in input data.
(: read-board (-> Path-String Board))
(define (read-board filename)
  "Reads and parses the board from filename."
  (let ([build-board : (-> Input-Port Board)
                      (lambda(in)
                        (for/hasheq : Board
                                    ([line (in-lines in)]
                                     [y (in-naturals)])
                          (let ([xs : Line
                                    (for/list ([c (in-string line)]
                                               [x (in-naturals)]
                                               #:when (char=? c #\#))
                                      x)])
                          (values y xs))))])

    (hash-filter (call-with-input-file filename build-board)
                 (lambda(_ ls) (pair? ls)))))


(struct point ((abs : Integer) (ord : Integer)) #:type-name Point)

;; Here, simple little procedures that are easy to write.
(: on-board? (-> Board Point (U Boolean Line)))
(define (on-board? board p)
  "Is `p' in the `board'?"
  (let ([y (point-ord p)])
    (and (hash-has-key? board y)
         (memq (point-abs p) (hash-ref board y)))))

(: perp (-> Point Point))
(define (perp p)
  "Computes the vector perpendicular to `v', with the same magnitude
and counter clock wise."
  (point (- (point-ord p)) (point-abs p)))

(: vec (-> Point Point Point))
(define (vec p1 p2)
  "Computes the vector from `p1' to `p2'."
  (point (- (point-abs p2)
            (point-abs p1))
         (- (point-ord p2)
            (point-ord p1))))

(: translate (-> Point Point Point))
(define (translate p v)
  "Translates the point `p' by the vector `v'."
  (point (+ (point-abs p)
            (point-ord v))
         (+ (point-ord p)
            (point-ord v))))

(define-type Cmp (-> Integer Integer Boolean))

;; Define my own drop-while because the one  from srfi/1 is too slow.
;; pred is a predicate which takes an agurment of type A an returns a Boolean.
;; ls is a list of A
;; Returns a list of A, that is, drop elements in the front of list
;; that satisfies pred, and returns the remaining elements.
(: drop-while (All (A) (-> (-> A Boolean) (Listof A) (Listof A))))
(define (drop-while pred lst)
  (if (null? lst)
      '()
      (if (pred (car lst))
          (drop-while pred (cdr lst))
          lst)))

;; I achieved to write part1 in one procedure!
;; Thanks to ann and define-type
(: part1 (-> Board Integer))
(define (part1 board)
  "Counts the squares such as sides of each square are either
in a line, either in a column."
  ;; We sum for each line in the board.
  (for/sum ([y0 (in-list (hash-keys board))])
    (let ([xs (hash-ref board y0)])
      (for*/sum : Integer
                ;; for each # character on the current line
                ([x0 (in-list xs)]
                 ;; we keep only columns where x > x0
                 ;; the list of columns is sorted, we can use drop-while
                 ;; instead of filter.
                 [x (drop-while ((curry (ann >= Cmp)) x0)
                                xs)])
        ;; Then (point x0 y0) and (point x y0) are in the board.
        ;; We don't use the struct point and on-board? here for efficiency.
        (let* ([y (+ y0 (- x x0))]
               [line (hash-ref board y #f)])
          ;; we check if (point x0 y) and (point x y) are in the board.
          (if (and line
                   (memq x0 line)
                   (memq x line))
              1
              0))))))


;; I suspected the unordered result of hash-list implies
;; the wrong result in part2, so I sort it by key (line number).
;; But that produced the same wrong answer.
;; NOTE: hash->list doesn't take a second argument to produce
;; a sorted list as in racket. Not all procedure are the same
;; as in untyped racket. This also the case of the sort procedure
;; which cannot take the keyword #:key and #:cache-keys?
;; Or maybe this was the type annotation which caused an issue
;; but without type annotation that didn't work either.
(: board->list (-> Board BoardL))
(define (board->list board)
  (let ([yxss : BoardL (hash->list board)])
    (foldl insert '() yxss)))

;; To use with foldl to sort by insertion.
(: insert (-> Line BoardL BoardL))
(define (insert elt ls)
  "Inserts elt in the list ls sorted by the cdr of each element.
elt is a cons the line number and a list of column numbers."
  (if (null? ls)
      (cons elt '())
      (let* ([y : Integer (car elt)]
             [h (car ls)]
             [y1 : Integer (car h)])
        (if (y . (ann < Cmp) . y1)
            (cons elt ls)
            (cons h (insert elt (cdr ls)))))))

;; Compare is for lighten part2
;; Compare returns a function, to use with drop-while to keep only
;; lines where y > y0
(: compare (-> Integer (-> Line Boolean)))
(define (compare y0)
  (compose1 ((curry (ann >= Cmp)) y0)
            (ann car (-> Line Integer))))

;; That doesn't yield the right answer although the "same" method
;; works with untyped racket! I don't understand why.
;; Especially, I compared the data of two programs after
;; converting the hashtable to a list: there are identical.
;; I think the behavior of for*/sum isn't the same.
;; An interesting idea: use drop-while instead of filter, since
;; the lists are sorted. But drop-while is not in racket/typed
;; it is in srfi/1. So we need to give a type before using it.
;; Finally I wrote my own version of drop-while.
;; Try to rewrite part2 using foldl procedure: it was too horrific
;; and the result is the same, wrong answer with typed/racket and
;; good answer with untyped racket.
(: part2 (-> Board Integer))
(define (part2 board)
  "Counts the squares which sides are not in a line or a column."
  ;; yxss is a list of list, each list is line, the car is the line number,
  ;; the cdr is the column numbers of # characters.
  (let ([yxss (board->list board)]
        [on-board? : (-> Point (U Boolean Line))
                    ((curry on-board?) board)])
    (for/sum ([yxs0 (in-list yxss)])
      (let ([y0 : Integer (car yxs0)]) ; y0 is a line number
        (for/sum  : Integer
                  ;; x0 is a column number of a # character in
                  ;; the line number y0
                   ([x0 : Integer (in-list (cdr yxs0))])
          (let ([p0 (point x0 y0)])
            ;; Now we  have a first point in the board, we select all
            ;; others (point x y) such as x > x0 and y > y0 that are in the
            ;; board.
            (for*/sum : Integer
                      ([yxs : Line (drop-while (compare y0) yxss)]
                       [x : Integer
                          (drop-while ((curry (ann >= Cmp)) x0)
                                      (cdr yxs))])
            (let* ([y : Integer (car yxs)]
                   [p (point x y)]
                   ;; make a vector v orthogonal to the vector (vec p0 p)
                   ;; with the same magnitude.
                   [v (perp (vec p0 p))]
                   ;; Creates two points by translation
                   [p1 (translate p0 v)]
                   [p2 (translate p v)])
              ;; then (p0, p, p1, p2) shapes a square.
              ;; p0 and p are in the board, is it the case for p1 and p2?
              (if (and (on-board? p1)
                       (on-board? p2))
                  1
                  0)))))))))

(: display-solution (-> String Integer Void))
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
