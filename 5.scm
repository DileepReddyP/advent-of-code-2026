(use-modules (statprof)
             ;; ice-9
             (ice-9 q)
             (ice-9 peg)
             (ice-9 match)
             (ice-9 hash-table)
             (ice-9 textual-ports)
             ;; srfi
             (srfi srfi-1)
             (srfi srfi-26)
             (srfi srfi-42)
             (srfi srfi-71)
             ;; local
             (aoc-common))

(define *example-data*
  "[9] [*9] [/2] [1->9] [oct] [bksp]")

(define *part-5-data*
  (string-trim-both
   (call-with-input-file "./5.txt" get-string-all)))

(define (button-press button disp)
  (match button
    [(? (cut string-any #\o <>))
     (number->string (string->number disp) 8)]
    [(? (cut string-any #\b <>))
     (if (= (string-length disp) 1)
      "0"
      (string-drop-right disp 1))]
    [(? (cut string-any #\* <>))
     (number->string (* (string->number disp)
                        (char->number (string-ref button 2))))]
    [(? (cut string-any #\/ <>))
     (number->string (floor-quotient (string->number disp)
                                     (char->number (string-ref button 2))))]
    [(? (cut string-any #\> <>))
     (string-ec (:string digit disp)
                (if (char=? digit (string-ref button 1))
                    (string-ref button 4)
                    digit))]
    [_ (if (zero? (string->number disp))
           (substring button 1 2)
           (string-append disp (substring button 1 2)))]))

(define (all-possible-numbers buttons part1?)
  (let ([visited (make-hash-table)]
        [display-q (make-q)])
    (enq! display-q "0")
    (hash-set! visited "0" #t)
    (sum-ec (:while (:integers presses)
                    (if part1?
                        (< presses 3)
                        (not (q-empty? display-q))))
            (:range i (q-length display-q))
            (:let disp (deq! display-q))
            (:list button buttons)
            (:let next (button-press button disp))
            (not (> (string-length next) 4))
            (not (hash-ref visited next))
            (begin
              (hash-set! visited next #t)
              (enq! display-q next)
              (string->number next)))))

;; solution for part 1 only before bfs
;; (sum-ec (:range i 1 (1+ n))
;;         (:let button-seqs (list-permutations-with-repeats buttons i))
;;         (:list button-seq button-seqs)
;;         (:let disp (fold button-press "0" button-seq))
;;         (not (hash-ref num-set disp))
;;         (begin
;;           (hash-set! num-set disp #t)
;;           (string->number disp)))

(define (solve-5 data)
  (statprof
   (lambda ()
     (let* ([buttons (string-split data #\space)])
       (values (all-possible-numbers buttons #t)
               (all-possible-numbers buttons #f))))))
