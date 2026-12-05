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

(define-peg-pattern buttons-grammar body
  (and (* (and button-pattern (? ws)))
       (not-followed-by peg-any)))
(define-peg-pattern button-pattern body
  (and (ignore "[")
       (or swap-button div-button mul-button oct bksp num)
       (ignore "]")))
(define-peg-pattern div-button all
  (and (ignore "/") num))
(define-peg-pattern mul-button all
  (and (ignore "*") num))
(define-peg-pattern swap-button all
  (and num (ignore "->") num))
(define-peg-pattern oct all
  (ignore "oct"))
(define-peg-pattern bksp all
  (ignore "bksp"))
(define-peg-pattern num body
  (+ (range #\0 #\9)))
(define-peg-pattern ws none
  " ")

(define (button-press button disp)
  (match button
    ['oct
     (number->string (string->number disp) 8)]
    ['bksp
     (cond
      [(= (string-length disp) 1) "0"]
      [(zero? (string->number disp)) disp]
      [else (string-drop-right disp 1)])]
    [('mul-button a)
     (number->string (* (string->number a) (string->number disp)))]
    [('div-button a)
     (number->string (floor-quotient (string->number disp) (string->number a)))]
    [('swap-button a->b)
     (string-map (lambda (c)
                   (if (char=? c (string-ref a->b 0))
                       (string-ref a->b 1)
                       c))
                 disp)]
    [n (if (zero? (string->number disp))
           n
           (string-append disp n))]))

(define (parse-data data)
  (peg:tree (match-pattern buttons-grammar data)))

(define (all-possible-numbers buttons part1?)
  (let ([visited (make-hash-table)]
        [display-q (make-q)])
    (enq! display-q "0")
    (hash-set! visited "0" #t)
    (let loop ([total 0]
               [part1-presses 3])
      (if (or (and part1? (zero? part1-presses))
              (q-empty? display-q))
          total
          (loop (+ total
                   (sum-ec (:range i (q-length display-q))
                           (:let disp (deq! display-q))
                           (:list button buttons)
                           (:let next (button-press button disp))
                           (not (> (string-length next) 4))
                           (not (hash-ref visited next))
                           (begin
                             (hash-set! visited next #t)
                             (enq! display-q next)
                             (string->number next))))
                (1- part1-presses))))))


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
     (let* ([buttons (parse-data data)])
       (values (all-possible-numbers buttons #t)
               (all-possible-numbers buttons #f))))))
