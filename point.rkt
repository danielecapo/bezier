#lang racket


;; DATA
; A point defined in a 2D space
; point-x
; Point -> Real
; Produce the x coordinate of the point

; point-y
; Point -> Real
; Produce the y coordinate of the point

(struct point (x y)
  #:transparent)


; Point Point ... -> Point
; Produce a new point whose coordinates are the sum of the coordinates of the given points
(define (point+ p1 . ps)
  (if (null? ps)
      (struct-copy point p1)
      (point (apply + (map point-x (cons p1 ps)))
             (apply + (map point-y (cons p1 ps))))))

; Point Point ... -> Point
; Produce a new point whose coordinates are the sum of the coordinates of the given points
(define (point- p1 . ps)
  (if (null? ps)
      (point (- (point-x p1)) (- (point-y p1)))
      (point (apply - (map point-x (cons p1 ps)))
             (apply - (map point-y (cons p1 ps))))))

  