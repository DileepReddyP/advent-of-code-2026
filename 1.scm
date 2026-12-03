(use-modules (statprof)
             (ice-9 peg)
             (ice-9 match)
             (srfi srfi-1)
             (srfi srfi-26)
             (srfi srfi-42)
             (srfi srfi-71)
             (ice-9 hash-table)
             (ice-9 textual-ports))

(define *example-data*
  "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
")

(define *part-1-data*
  (call-with-input-file "./1.txt" get-string-all))

(define (id-counter idlist)
  (let ([id-count (make-hash-table)])
    (do-ec (:list idstr (string-split idlist #\newline))
           (not (string-null? idstr))
           (:let id (string->number idstr))
           (hash-set! id-count id (1+ (hash-ref id-count id 0))))
    id-count))

(define (mult-3-ids id-count sorter)
  (let* ([ids-alist (hash-map->list cons id-count)]
         [ids-sorted (sort ids-alist (lambda (a b) (sorter (cdr a) (cdr b))))])
    (product-ec (:list kv (take ids-sorted 3))
                (car kv))))

(define (solve-1 data)
  (statprof
   (lambda ()
     (let ([id-count (id-counter data)])
       (values (mult-3-ids id-count >)
               (mult-3-ids id-count <))))))
