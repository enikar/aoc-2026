#lang racket

(provide motif
         read-datas
         roll-motif
         part1
         build-prog
         next-instruction
         part2
         display-solution
         rkday2-main)

(define motif "roygbv")

(define (read-datas filename)
  "Reads the single line of input datas."
  (call-with-input-file filename read-line))

(define (roll-motif pattern idx)
  "Rolls the pattern to make it repetitive."
  (append (drop pattern idx) (take pattern idx)))

(define (part1 prog)
  "Solves part1"
  (let ((lg (string-length motif)))
    (for/fold ([d 0]
               [pat (string->list motif)]
               #:result d)
              ([instr (in-string prog)])
      (let ((idx (index-of pat instr eq?)))
        (cond
          [(= idx 0) (values (+ d lg) pat)]
          [else (values (+ d idx) (roll-motif pat idx))])))))

(define (build-prog prog)
  "Builds a dictionnary list of char and their frequency."
  (for/fold ([assocs (make-immutable-hash)])
            ([instr (in-string prog)])
    (dict-set assocs
              instr
              (add1 (dict-ref assocs instr 0)))))

(define (next-instruction lg prog pattern)
  "Yields the crossed distance and the next instruction."
  (let loop ([rg (inclusive-range lg 1 -1)]
             [pat (cons (car pattern)
                        (reverse (cdr pattern)))])
    (let ((instr (car pat)))
      (if (dict-has-key? prog instr)
          (values (car rg) instr)
          (loop (cdr rg) (cdr pat))))))

(define (part2 prog)
  "Solves part2"
  (let ([lg (string-length motif)])
    (let loop ([pat (string->list motif)]
               [assocs (build-prog prog)]
               [d 0])
      (if (zero? (dict-count assocs))
          d
          (let-values ([(idx instr) (next-instruction lg assocs pat)])
            (let ([cnt (dict-ref assocs instr)])
              (loop [roll-motif pat idx]
                    [dict-remove assocs instr]
                    [+ d idx (* lg (- cnt 1))])))))))

(define (display-solution part sol)
  "Displays `sol' for `part'."
  (display (format "~a: ~a~%" part sol)))

(define (rkday2-main)
  (let ((prog (read-datas "day2.txt")))
    (display-solution "Part1" (part1 prog))
    (display-solution "Part2" (part2 prog))))

(rkday2-main)
