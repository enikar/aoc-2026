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
  (let ([y (point-ord p)])
    (and (hash-has-key? board y)
         (memq (point-abs p) (hash-ref board y)))))

(: perp (-> Point Point))
(define (perp p)
  (point (- (point-ord p)) (point-abs p)))

(: vec (-> Point Point Point))
(define (vec p1 p2)
  (point (- (point-abs p2)
            (point-abs p1))
         (- (point-ord p2)
            (point-ord p1))))

(: translate (-> Point Point Point))
(define (translate p v)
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
  (for/sum ([y0 (in-list (hash-keys board))])
    (let ([xs (hash-ref board y0)])
      (for*/sum : Integer
                ([x0 (in-list xs)]
                 [x (drop-while ((curry (ann >= Cmp)) x0)
                                xs)])
        (let* ([y (+ y0 (- x x0))]
               [line (hash-ref board y #f)])
          (if (and line
                   (memq x0 line)
                   (memq x line))
              1
              0))))))

;; compare is for use in repl only.
;; I tried to use it in part2, but the type system didn't
;; approve it.
(: compare (-> Integer (-> Line Boolean)))
(define (compare y0)
  (compose1 ((curry (ann < Cmp)) y0)
            (ann car (-> Line Integer))))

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
  (if (null? ls)
      (cons elt '())
      (let* ([y : Integer (car elt)]
             [h (car ls)]
             [y1 : Integer (car h)])
        (if (y . (ann < Cmp) . y1)
            (cons elt ls)
            (cons h (insert elt (cdr ls)))))))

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
  (let ([yxss (board->list board)]
        [on-board? : (-> Point (U Boolean Line))
                    ((curry on-board?) board)])
    (for/sum ([yxs0 (in-list yxss)])
      (let ([y0 : Integer (car yxs0)])
        (for/sum  : Integer
                   ([x0 : Integer (in-list (cdr yxs0))])
          (let ([p0 (point x0 y0)])
            (for*/sum : Integer
                      ([yxs : Line (drop-while (compose1
                                               ((curry (ann >= Cmp)) y0)
                                               (ann car (-> Line Integer)))
                                              yxss)]
                       [x : Integer
                          (drop-while ((curry (ann >= Cmp)) x0)
                                      (cdr yxs))])
            (let* ([y : Integer (car yxs)]
                   [p (point x y)]
                   [v (perp (vec p p0))]
                   [p1 (translate p0 v)]
                   [p2 (translate p v)])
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
