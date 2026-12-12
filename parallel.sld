(define-library (wqy24 parallel)
 (import (scheme base))
 (export pmap)
 (cond-expand
  [gauche
   (import (scheme case-lambda) (only (srfi 1) zip) (rename (gauche control) (pmap gauche-pmap)))
   (begin
    (define pmap
     (case-lambda
      [(proc l1) (pmap proc l1)]
      [(proc . ls) (pmap (lambda (as) (apply proc as)) (zip ls))])))]
  [else (begin (define pmap map))]))
