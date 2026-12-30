#lang racket/base
(require racket/contract/base
         racket/list
         (prefix-in m: math/number-theory))

(provide
 (contract-out
  [n-groups (-> (listof any/c) natural-number/c (listof (listof any/c)))]
  [quadratic-solutions (-> real? real? real? (listof real?))]
  ))

; n-groups
; List [Any], Natural -> List of List [Any]
; (n-groups '(a b c d e f) 2) -> '((a b) (b c) (c d) (d e) (e f))
; (n-groups '(a b c d e f g) 3) -> '((a b c) (c d e) (e f g))
(define (n-groups lst n)
  (if (or (null? lst) (null? (cdr lst)))
      null
      (let-values ([(f rest) (split-at lst (- n 1))])
        (cons (append f (list (car rest)))
              (n-groups rest n)))))


; Real Real Real -> (Listof Real)
; produces the solutions of a quadratic equations
(define (quadratic-solutions a b c)
  (if (= a 0)
      (list (/ (- c) b))
      (m:quadratic-solutions a b c)))


