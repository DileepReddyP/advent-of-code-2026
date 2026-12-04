(use-modules (statprof)
             (ice-9 peg)
             (aoc-common)
             (ice-9 match)
             (srfi srfi-1)
             (srfi srfi-26)
             (srfi srfi-42)
             (srfi srfi-71)
             (ice-9 hash-table)
             (ice-9 textual-ports))

(define *example-data*
  "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r")

(define *part-4-data*
  (string-trim-both
   (call-with-input-file "./4.txt" get-string-all)))

(define (shortest-repeating-instruction barcode n)
  (let* ([len (string-length barcode)]
         [instrs (make-string n #\?)])
    (if (every?-ec (:range i len)
                   (:let c (string-ref barcode i))
                   (:let j (modulo i n))
                   (:let instr (string-ref instrs j))
                   (cond
                    [(char=? c #\?) #t]
                    [(char=? instr #\?)
                     (string-set! instrs j c)
                     #t]
                    [else (char=? instr c)]))
        n
        (shortest-repeating-instruction barcode (1+ n)))))

(define (solve-4 data)
  (statprof
   (lambda ()
     (let* ([barcodes (string-split data #\newline)]
            [megacode (string-concatenate barcodes)])
       (values (sum-ec (:list barcode barcodes)
                       (shortest-repeating-instruction barcode 1))
               (shortest-repeating-instruction megacode 1))))))
