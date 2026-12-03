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
  "#######
#######
#######
#######
#######
#######
#######")

(define *part-3-data*
  (string-trim-both
   (call-with-input-file "./3.txt" get-string-all)))

(define e-s-se '(0.0+1.0i 1.0+0.0i 1.0+1.0i))

(define (generate-rotated-dirs h w)
  (list-ec (:range a 1 (min h w))
           (:range b 0 (- (min h w) a))
           (if (= (gcd a b) 1))
           (:let p (grid-pos a b))
           (:let q (* p 0.0+1.0i))
           (list p q (+ p q))))

(define (square-count square-grid dirs pos n acc)
  (let ([corners (list-ec (:list d dirs)
                          (hash-ref square-grid (+ pos (* n d))))])
    (if (any not corners)
        acc
        (square-count square-grid
                      dirs
                      pos
                      (1+ n)
                      (if (any (cut char=? #\. <>) corners)
                          acc
                          (1+ acc))))))

(define (count-squares square-grid dirs-list)
  (hash-fold (lambda (pos c acc)
               (if (char=? c #\.)
                   acc
                   (+ acc (sum-ec (:list ds dirs-list)
                                  (square-count square-grid ds pos 1 0)))))
             0
             square-grid))

(define (solve-3 data)
  (statprof
   (lambda ()
     (let ([square-grid h w (create-grid-dict data)])
       (values (count-squares square-grid (list e-s-se))
               (count-squares square-grid (generate-rotated-dirs h w)))))))
