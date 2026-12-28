#lang typed/racket ;;#:no-optimize

;; I reduce the type of drop-while to the use I have in part1.
;; But it is too restrictive, I can't use this in part2 to
;; select lines.
;; I wanted to use a (All (A)), I don't know the syntax in this case.
;; I found it in the package plot. That's in construction, step by
;; step :)
;; But I give up with drop-while because the performance are
;; really worst.
;; It's better with my own definition of drop-while.
;; (require/typed
;;     srfi/1
;;   [drop-while (All (A) (-> (-> A Boolean) (Listof A) (Listof A)))])

(define-type Line (Listof Integer))
(define-type Board (Immutable-HashTable Integer (Listof Integer)))
(define-type BoardL (Listof Line))

;; I split read-board, else racket produces too many complains about
;; types that I don't know how to solve.
(: read-board (-> String Board))
(define (read-board filename)
  (call-with-input-file filename build-board))

;; For now, I write little functions, so it's easy
;; to declare their types.
(: build-line (-> String (Listof Integer)))
(define (build-line line)
  (for/list ([c (in-string line)]
             [x (in-naturals)]
             #:when (char=? c #\#))
    x))

;; Is there a function to read all lines from a port?
;; Yes, it's called file->lines but it takes a filepath
;; not a port, and as I use call-with-input-file…
;; Better, there is port->lines!
;; I just wrote it.
;; (: lines (-> Input-Port (Listof String)))
;; (define (lines in)
;;   (for/list ([line (in-lines in)])
;;     line))

;; Here I whished to use map and a range… but the type
;; system doesn't infer many things. Fortunately, I managed
;; to use a simple for/list.
(: numbered (All (A) (-> (Listof A) (Listof (Pairof Integer A)))))
(define (numbered ls)
  (for/list ([al (in-list ls)]
             [n (in-naturals)])
    (cons n al)))


;; I didn't achieve to write build as a local function
;; in build-board as I used to.
(: build (-> Line Board Board))
(define (build  ln h)
  (let ([y (car ln)]
        [xs (cdr ln)])
    (if (null? xs)
        h
        (hash-set h (car ln) (cdr ln)))))

;; As I didn't achieve to use for/hasheq, then I fall back
;; to use foldl (for/fold was not a success either).
;; In addition, in typed/racket for/hasheq produces a mutable
;; HashTable (this is not what said the doc…).
;; And hash-filter doesn't exist in type/racket.
;; Maybe I need to learn how to require/typed.
(: build-board (-> Input-Port Board))
(define (build-board in)
  (let ([ls (map build-line (port->lines in))])
    ;; I had to define the initial accumulator
    ;; seperatly, because I don't know how
    ;; to declare its type in the fold call.
    ;; Maybe, I had to use (ann (make-immutable-hasheq) Board)
    ;; It works!
    ;; [h : Board (make-immutable-hasheq)])
    (foldl build (ann (make-immutable-hasheq) Board) (numbered ls))))

(struct point ((abs : Integer) (ord : Integer)) #:type-name Point)

;; Here, simple little procedures that are easy to write.
(: on-board? (-> Point Board (U Boolean (Listof Integer))))
(define (on-board? p board)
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
      (let ([h (car lst)])
        (if (pred h)
            (drop-while pred (cdr lst))
            (cons h (drop-while pred (cdr lst)))))))

;; This is a shortcut to use in for iterator forms.
;; I need to do it directly without the procedure in-list.
;; Like drop-while but produces a sequence.
(: in-drop-while (All (A) (-> (-> A Boolean) (Listof A) (Sequenceof A))))
(define (in-drop-while pred lst)
  (in-list (drop-while pred lst)))

;; (define (in-drop-while pred lst)
;;   (if (null? lst)
;;       empty-stream
;;       (let ([h (car lst)])
;;         (if (pred h)
;;             (in-drop-while pred (cdr lst))
;;             (stream-cons h (in-drop-while pred (cdr lst)))))))

;; I achieved to write part1 in one procedure!
;; Thanks to ann and define-type
(: part1 (-> Board Integer))
(define (part1 board)
  (for/sum ([y0 (in-list (hash-keys board))])
    (let ([xs (hash-ref board y0)])
      (for*/sum : Integer
                ([x0 (in-list xs)]
                 [x (in-drop-while ((curry (ann >= Cmp)) x0)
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
;; Finally I wrote mine version of drop-while.
(: part2 (-> Board Integer))
(define (part2 board)
  (let ([yxss (board->list board)])
    (for/sum ([yxs0 (in-list yxss)])
      (let ([y0 : Integer (car yxs0)])
        (for*/sum  : Integer
                   ([x0 : Integer (in-list (cdr yxs0))]
                    [yxs : Line (in-drop-while (compose1
                                                ((curry (ann >= Cmp)) y0)
                                                (ann car (-> Line Integer)))
                                               yxss)])
          (for/sum : Integer
                   ([x : Integer
                       (in-drop-while ((curry (ann >= Cmp)) x0)
                                      (cdr yxs))])
            (let* ([y : Integer (car yxs)]
                   [p0 (point x0 y0)]
                   [p (point x y)]
                   [v (perp (vec p p0))]
                   [p1 (translate p0 v)]
                   [p2 (translate p v)])
              (if (and (on-board? p1 board)
                       (on-board? p2 board))
                  1
                  0))))))))

(: display-solution (-> String Integer Void))
(define (display-solution part sol)
  "Displays `sol' for `part'."
  (display (format "~a: ~a~%" part sol)))

(define (rkday3-main)
  (let* ([board (read-board "day3.txt")]
         [p1 (part1 board)])
    (display-solution "Part1" p1)
    (display-solution "Part2" (+ p1 (part2 board)))))

(rkday3-main)
