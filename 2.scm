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
  "roygbvroygbvroygbv")

(define *part-2-data*
  (string-trim-both
   (call-with-input-file "./2.txt" get-string-all)))

(define (color->number c)
  (match c
    [#\r 0]
    [#\o 1]
    [#\y 2]
    [#\g 3]
    [#\b 4]
    [#\v 5]))

(define (waypoints-modulo program)
  (sum-ec (:parallel (:string c (string-append "r" program))
                     (:string n program))
          (:let ci (color->number c))
          (:let ni (color->number n))
          (:let diff (modulo (- ni ci) 6))
          (if (zero? diff) 6 diff)))

;; because the only non-6 length steps are character changes
;; so you lose a max of 5 steps
(define (waypoints-rearranged program)
  (- (* 6 (string-length program))
     (cond
      [(string-any #\o program) 5]
      [(string-any #\y program) 4]
      [(string-any #\g program) 3]
      [(string-any #\b program) 2]
      [(string-any #\v program) 1]
      [else 0])))

(define (solve-2 data)
  (statprof
   (lambda ()
     (values (waypoints-modulo data)
             (waypoints-rearranged data)))))
