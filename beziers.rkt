#lang racket/base

(require racket/draw
         racket/contract/base
         racket/list
         racket/function
         racket/match
         racket/class
         racket/math
         racket/bool
         ;(prefix-in m: math/number-theory)
         (prefix-in pict: slideshow/pict)
         (only-in gls
                  method
                  add-method)
         "vec.rkt"
         "bounding-box.rkt"
         "utilities.rkt"
         "legendregauss.rkt")

;;; AI-WRITTEN CODE: BEGIN (provide)
; Vectors, bounding boxes and the generic transformations are provided by vec.rkt
; and bounding-box.rkt

(provide
 (contract-out
  ; Segments
  [struct line-segment ((p0 vec?)
                        (p1 vec?))]
  [struct quadratic-segment ((p0 vec?)
                             (p1 vec?)
                             (p2 vec?))]
  [struct cubic-segment ((p0 vec?)
                         (p1 vec?)
                         (p2 vec?)
                         (p3 vec?))]
  [bezier-segment? (-> any/c boolean?)]
  [bezier-segment/c flat-contract?]
  [list->bezier-segment (-> (listof vec?) bezier-segment/c)]
  [bezier-segment->list (-> bezier-segment/c (listof vec?))]
  [bezier-segment-reverse (-> bezier-segment/c bezier-segment/c)]
  [bezier-segment-control-points (-> bezier-segment/c (listof vec?))]
  [bezier-segment-endpoints (-> bezier-segment/c (list/c vec? vec?))]
  [quadratic->cubic-bezier-segment (-> quadratic-segment? cubic-segment?)]
  [line->quadratic-bezier-segment (-> line-segment? quadratic-segment?)]
  [line->cubic-bezier-segment (-> line-segment? cubic-segment?)]
  [bezier-derivative (-> (or/c quadratic-segment? cubic-segment?)
                         (or/c line-segment? quadratic-segment?))]
  [point-at-time (-> bezier-segment/c (real-in 0 1) vec?)]
  [time-at-point (-> bezier-segment/c vec? real?)]
  [split-at-time (-> bezier-segment/c (real-in 0 1)
                     (list/c (or/c bezier-segment/c #f) (or/c bezier-segment/c #f)))]
  [split-at-point (-> bezier-segment/c vec? (listof bezier-segment/c))]
  [bezier-segment-split-at-extrema (-> bezier-segment/c path?)]
  [bezier-segment-length (-> bezier-segment/c (and/c real? (not/c negative?)))]
  [bezier-segment-polygonize (-> bezier-segment/c exact-positive-integer? (listof vec?))]
  [bezier-segment-polygonize-regular (-> bezier-segment/c exact-positive-integer? (listof vec?))]
  [time-for-length (->* (bezier-segment/c (and/c real? positive?))
                        ((and/c real? positive?))
                        real?)]
  [bezier-segment-roots (->* ((or/c line-segment? quadratic-segment?))
                             ((or/c 'x 'y))
                             (listof (real-in 0 1)))]
  [find-extremes (->* ((or/c quadratic-segment? cubic-segment?))
                      ((or/c 'x 'y))
                      (listof (real-in 0 1)))]
  [bezier-endpoints-bounding-box (-> bezier-segment/c bounding-box/c)]
  [bezier-endpoints-at-extrema? (-> bezier-segment/c boolean?)]
  [bezier-segment-bounding-box (-> bezier-segment/c bounding-box/c)]
  [bezier-segment-signed-area (-> bezier-segment/c real?)]
  [bezier-segment-is-clockwise? (-> bezier-segment/c boolean?)]
  [segment-intersect-hor (-> real? bezier-segment/c (listof real?))]
  [segment-intersections (-> bezier-segment/c bezier-segment/c (listof vec?))]
  [bezier-intersections (-> (listof bezier-segment/c) (listof bezier-segment/c) (listof vec?))]
  ; Paths
  [struct path ((segments (non-empty-listof bezier-segment/c))
                (closed? boolean?))]
  [struct path-point ((position vec?)
                      (on-curve? boolean?))]
  [closed-path/c flat-contract?]
  [path->points (-> path? (listof path-point?))]
  [points->path (->* ((listof path-point?) boolean?)
                     (#:quadratic? boolean?)
                     path?)]
  [path-nodes (-> path? (listof vec?))]
  [path-move-node (-> path? natural-number/c vec? path?)]
  [path-map-segments (-> (-> bezier-segment/c bezier-segment/c) path? path?)]
  [path-length (-> path? (and/c real? (not/c negative?)))]
  [path-split-at-time (-> path? natural-number/c (real-in 0 1) (listof (or/c path? #f)))]
  [path-find-extremes (->* (path?)
                           ((or/c 'x 'y))
                           (listof (cons/c natural-number/c (real-in 0 1))))]
  [path-split-at-extrema (-> path? path?)]
  [path-bounding-box (-> path? bounding-box/c)]
  [path-signed-area (-> closed-path/c real?)]
  [path-reverse (-> path? path?)]
  [clockwise? (-> closed-path/c boolean?)]
  [clockwise (-> closed-path/c closed-path/c)]
  [c-clockwise (-> closed-path/c closed-path/c)]
  [point-inside-path? (-> vec? closed-path/c boolean?)]
  ; Boolean operations
  [bezier-subtract (-> closed-path/c closed-path/c (listof closed-path/c))]
  [bezier-union (-> closed-path/c closed-path/c (listof closed-path/c))]
  [bezier-intersection (-> closed-path/c closed-path/c (listof closed-path/c))]
  ; Drawing
  [bezier-segment->path (-> bezier-segment/c (is-a?/c dc-path%) void?)]
  [path->drawing-path (-> path? (is-a?/c dc-path%) void?)]
  [bezier-segments->pict (->* () () #:rest (listof (or/c bezier-segment/c path?)) pict:pict?)]))

;;; AI-WRITTEN CODE: END (provide)

; Data Definition



; A Bezier segment is a curve of nth degree defined by n points
; where n is the degree of the curve + 1
; Here we define three type of bezier curve:
; Line Segment 
; Quadratic Segment
; Cubic Segment

(struct line-segment (p0 p1)
  #:transparent)
(struct quadratic-segment (p0 p1 p2)
  #:transparent)
(struct cubic-segment (p0 p1 p2 p3)
  #:transparent)


; Any -> Boolean
; True if the argument is a Line, Quadratic or Cubic segment
(define (bezier-segment? o)
  (or (line-segment? o)
      (quadratic-segment? o)
      (cubic-segment? o)))


(define bezier-segment/c (flat-named-contract 'bezier-segment/c bezier-segment?))


; Listof Vec -> BezierSegment
; Construct a bezier segment from a list of Vec
(define (list->bezier-segment vs)
  (match vs
    [(list p1 p2) (line-segment p1 p2)]
    [(list p1 p2 p3) (quadratic-segment p1 p2 p3)]
    [(list p1 p2 p3 p4) (cubic-segment p1 p2 p3 p4)]
    [_ (error "Unsupported bezier segment")]))

; BezierSegment -> Listof Vec
; Produce a list of the points (as Vec) of the Bezier segment
(define (bezier-segment->list b)
  (match b
    [(line-segment p1 p2) (list p1 p2)]
    [(quadratic-segment p1 p2 p3) (list p1 p2 p3)]
    [(cubic-segment p1 p2 p3 p4) (list p1 p2 p3 p4)]
    [_ (error "Object is not a valid Bezier segment")]))

; BezierSegment -> BezierSegment
; Produces a new BezierSegment with the order of points reversed
(define (bezier-segment-reverse b)
  (match b
    [(line-segment p1 p2) (line-segment p2 p1)]
    [(quadratic-segment p1 p2 p3) (quadratic-segment p3 p2 p1)]
    [(cubic-segment p1 p2 p3 p4) (cubic-segment p4 p3 p2 p1)]
    [_ (error "Object is not a valid Bezier segment")]))

; BezierSegment -> Listof Vec
; Produces a list with the control points (without endpoints)
; of the Bezier segment. The list can be empty for line segments
(define (bezier-segment-control-points b)
  (match b
    [(line-segment _ _) null]
    [(quadratic-segment _ p2 _) (list p2)]
    [(cubic-segment _ p2 p3 _) (list p2 p3)]
    [_ (error "Object is not a valid Bezier segment")]))

; BezierSegment -> (List Vec Vec)
; Produces a list with the endpoints
; of the Bezier segment. 
(define (bezier-segment-endpoints b)
  (match b
    [(line-segment p1 p2) (list p1 p2)]
    [(quadratic-segment p1 _ p3) (list p1 p3)]
    [(cubic-segment p1 _ _ p4) (list p1 p4)]
    [_ (error "Object is not a valid Bezier segment")]))

; BezierSegment Real -> Vec
; Produces the position of the Bezier segment at time t
; with 0 <= t <= 1
(define (point-at-time b t)
  (match b
    [(line-segment p0 p1)
     (vec+ (vec* (vec- p1 p0) t) p0)]
    [(quadratic-segment p0 p1 p2)
     (vec+ p1
           (vec* (vec- p0 p1) (sqr (- 1 t)))
           (vec* (vec- p2 p1) (sqr t)))]
    [(cubic-segment p0 p1 p2 p3)
     (vec+ (vec* p0 (expt (- 1 t) 3))
           (vec* p1 (* 3 t (sqr (- 1 t))))
           (vec* p2 (* 3 (- 1 t) (sqr t)))
           (vec* p3 (expt t 3)))]
    [_ (error "Object is not a valid Bezier segment")]))

; (or QuadraticSegment CubicSegment) -> (or LineSegment QuadraticSegment)
; Produces a Bezier Segment that represents the derivative
; of the given quadratic or cubic Bezier segment
(define (bezier-derivative b)
  (match b
    [(quadratic-segment p0 p1 p2)
     (line-segment (vec* (vec- p1 p0) 2)
                   (vec* (vec- p2 p1) 2))]
    [(cubic-segment p0 p1 p2 p3)
     (quadratic-segment (vec* (vec- p1 p0) 3)
                        (vec* (vec- p2 p1) 3)
                        (vec* (vec- p3 p2) 3))]
    [_ (error "Object is not a valid Bezier segment")]))


; BezierSegment Real -> (List BezierSegment BezierSegment)
; Split the Bezier segment and produces two Bezier segments
; of the same order of the given segment.
; If t is 0 or 1 the first or second segment, respectively,
; is #f
(define (split-at-time b t)
  (match t
    [0 (list #f b)]
    [1 (list b #f)]
    [_ (match b
         [(line-segment p0 p1)
          (let ([p (point-at-time b t)])
            (list (line-segment p0 p)
                  (line-segment p p1)))]
         [(quadratic-segment p0 p1 p2)
          (let ([p (point-at-time b t)]
                [p01 (point-at-time (line-segment p0 p1) t)]
                [p12 (point-at-time (line-segment p1 p2) t)])
            (list (quadratic-segment p0 p01 p)
                  (quadratic-segment p p12 p2)))]
         [(cubic-segment p0 p1 p2 p3)
          (let ([p (point-at-time b t)]
                [p01 (point-at-time (line-segment p0 p1) t)]
                [p10 (point-at-time (quadratic-segment p0 p1 p2) t)]
                [p23 (point-at-time (quadratic-segment p1 p2 p3) t)]
                [p32 (point-at-time (line-segment p2 p3) t)])
            (list (cubic-segment p0 p01 p10 p)
                  (cubic-segment p p23 p32 p3)))])]))

;;; AI-WRITTEN CODE: BEGIN (time-at-point)

; (Listof Real) Real -> Real
; Produces the value at time t of the Bezier polynomial with the given
; coefficients, without the rounding that vec does
(define (bezier-value cs t)
  (cond [(null? (cdr cs)) (car cs)]
        ; exactly the last endpoint: with inexact numbers a + (b - a) can differ from b
        [(= t 1) (last cs)]
        [else (bezier-value (map (lambda (a b) (+ a (* t (- b a))))
                                 (drop-right cs 1)
                                 (cdr cs))
                            t)]))

; (or QuadraticSegment CubicSegment) Vec Real -> Real
; Produces the time t for which B(t) is the given point, or +nan.0 if no
; time gives a point within tolerance.
; Between two consecutive extremes a coordinate only grows or only shrinks, so
; there is at most one time where it has the value we look for, and bisection
; finds it. The times found on both axes are candidates, the nearest one wins
(define (curve-time-at-point b p tolerance)
  (define points (bezier-segment->list b))
  (define xs (map vec-x points))
  (define ys (map vec-y points))
  (define (distance t)
    (sqrt (+ (sqr (- (bezier-value xs t) (vec-x p)))
             (sqr (- (bezier-value ys t) (vec-y p))))))
  (define (bisect cs n lower upper)
    (define growing? (< (bezier-value cs lower) (bezier-value cs upper)))
    (for/fold ([lo lower] [hi upper] #:result (/ (+ lo hi) 2.0))
              ([_ 50])
      (define middle (/ (+ lo hi) 2.0))
      (if (eq? growing? (< (bezier-value cs middle) n))
          (values middle hi)
          (values lo middle))))
  (define (candidates cs n axis)
    (define limits (sort (append '(0 1) (find-extremes b axis)) <))
    (append limits
            (for/list ([lower limits]
                       [upper (cdr limits)]
                       #:when (let ([v1 (bezier-value cs lower)]
                                    [v2 (bezier-value cs upper)])
                                (< (min v1 v2) n (max v1 v2))))
              (bisect cs n lower upper))))
  (define nearest
    (argmin distance (append (candidates xs (vec-x p) 'x)
                             (candidates ys (vec-y p) 'y))))
  (if (<= (distance nearest) tolerance) nearest +nan.0))

; LineSegment Vec Real -> Real
; Produces the time t for which B(t) is the given point, or +nan.0 if the
; point is farther than tolerance from the line segment
(define (line-time-at-point b p tolerance)
  (match-define (line-segment p0 p1) b)
  (define d (vec- p1 p0))
  (define d2 (dot-prod d d))
  ; the nearest point of the line is the projection of p
  (define t (if (= d2 0)
                0
                (max 0 (min 1 (/ (dot-prod (vec- p p0) d) d2)))))
  (define dx (- (+ (vec-x p0) (* t (vec-x d))) (vec-x p)))
  (define dy (- (+ (vec-y p0) (* t (vec-y d))) (vec-y p)))
  (if (<= (sqrt (+ (sqr dx) (sqr dy))) tolerance) t +nan.0))

; BezierSegment Vec -> Real
; Produces the time t for which B(t) is the given point, or +nan.0 if the point
; is not on the segment.
; The coordinates of a Vec are rounded, so a point is on a line or a quadratic
; when it is within 10 times precision; for cubics the tolerance is 1 unit
(define (time-at-point b p)
  (match b
    [(line-segment _ _) (line-time-at-point b p (* 10 (precision)))]
    [(quadratic-segment _ _ _) (curve-time-at-point b p (* 10 (precision)))]
    [(cubic-segment _ _ _ _) (curve-time-at-point b p 1)]
    [_ (error "Object is not a valid Bezier segment")]))

;;; AI-WRITTEN CODE: END (time-at-point)


; (or QuadraticSegment CubicSegment) -> Real
; Produces the length of the quadratic or cubic segment
(define (quadratic-cubic-length b)
  (let [(d (bezier-derivative b))]
    (* 0.5
       (foldl (lambda (c t acc)
                (+ acc (* c (vec-length (point-at-time d (+ 0.5 (* t 0.5)))))))
              0 c-values t-values))))

; Segment -> Real
; Produces the length of the segment
(define (bezier-segment-length b)
  (match b
    [(line-segment p0 p1)
     (vec-length (vec- p1 p0))]
    [(or (struct quadratic-segment _) (struct cubic-segment _))
     (quadratic-cubic-length b)]
    [_ (error "Object is not a valid Bézier Segment")]))

; QuadraticSegment -> CubicSegment
; Produces a Cubic Segment raising the order of the Quadratic Segment
(define (quadratic->cubic b)
  (match b
    [(quadratic-segment p0 p1 p2)
     (cubic-segment p0
                    (vec+ p0 (vec* (vec- p1 p0) 2/3))
                    (vec+ p2 (vec* (vec- p1 p2) 2/3))
                    p2)]
    [_ (error "Object is not a valid Cubic Bézier Segment")]))

; BezierSegment Integer -> Listof Vec
; Produces a list of Vec representing the bezier segment as a polygon
; The list of points do not divide the bezier segment evenly
(define (bezier-segment-polygonize b n)
  (map (lambda (t) (point-at-time b t))
     (map (lambda (r) (* r (/ 1.0 n))) (range 0 (+ 1 n)))))


; BezierSegment Integer -> Listof Vec
; Produces a list of Vec representing the bezier segment as a polygon
; The list of points divides the bezier segment evenly
; AI-written fix: works with lines too, always produces n + 1 points, and the
; precision depends on the length of the parts, so small segments are divided evenly
(define (bezier-segment-polygonize-regular b n)
  (let* ([sl (bezier-segment-length b)]
         [part (/ sl n)]
         [endpoints (bezier-segment-endpoints b)])
    (append
     (list (car endpoints))
     (for/list ([i (in-range 1 n)])
       (if (= sl 0)
           (car endpoints)
           (point-at-time b (time-for-length b (* i part) (/ part 1000)))))
     (cdr endpoints))))
    
;  (map (lambda (t) (point-at-time b t))
;     (map (lambda (r) (* r (/ 1.0 n))) (range 0 (+ 1 n)))))



; (or QuadraticSegment CubicSegment) PositiveReal -> Real
; Produces the time t when the segment reaches the given length
(define (quadratic-cubic-time-for-length b l [precision 1])
  (define total-length (quadratic-cubic-length b))
  (define (find-nearest lower upper iterations)
    (let* ([d0 (if (= lower 0) 0 (quadratic-cubic-length (car (split-at-time b lower))))]
           [d1 (if (= upper 1) total-length (quadratic-cubic-length (car (split-at-time b upper))))]
           [ti (+ lower (* (/ (- l d0) (- d1 d0)) (- upper lower)))]
           [di (quadratic-cubic-length (car (split-at-time b ti)))])
      (cond [(= iterations 40) ti]
            [(<= (abs (- di l)) precision) ti]
            [else (if (> di l)
                      (find-nearest lower ti (+ iterations 1))
                      (find-nearest ti upper (+ iterations 1)))])))
  (find-nearest 0 1 0))

; BezierSegment PositiveReal PositiveReal -> Real
; Produces the time t when the segment reaches the given length
(define (time-for-length b l [precision 1])
  (match b
    ; AI-written fix: it raised an error
    [(line-segment _ _)
     (/ l (bezier-segment-length b))]
    [(or (struct quadratic-segment _) (struct cubic-segment _))
     (quadratic-cubic-time-for-length b l precision)]
    [_ (error "Object is not a valid Bézier Segment")]))


; BezierSegment (or 'x 'y) -> (Listof Real)
; produces the roots of a Bezier Segment for x=0 or y=0
(define (bezier-segment-roots b [axis 'x])
  (match b
    [(line-segment p0 p1)
     (let* ([axis-proc (if (symbol=? axis 'x) vec-x vec-y)]
            [p01 (- (axis-proc p0) (axis-proc p1))])
       (if (= p01 0)
           (list)
           (filter (lambda (x) (and (>= x 0) (<= x 1)))
                   (list (/ (axis-proc p0) (- (axis-proc p0) (axis-proc p1)))))))]
    [(quadratic-segment p0 p1 p2)
     (let ([axis-proc (if (symbol=? axis 'x) vec-x vec-y)])
       ; AI-written fix: without this check a segment that is constant on the
       ; axis has no equation to solve and causes a division by zero
       (if (= (axis-proc p0) (axis-proc p1) (axis-proc p2))
           (list)
           (filter (lambda (x) (and (>= x 0) (<= x 1)))
                   (quadratic-solutions
                    (+ (axis-proc p0) (* -2 (axis-proc p1)) (axis-proc p2))
                    (* 2 (- (axis-proc p1) (axis-proc p0)))
                    (axis-proc p0)))))]))
    
     


; DELETE???
; CubicSegment (or 'x 'y) -> (Listof Real)
; produces the times where the extremes of the segment are positioned
(define (cubic-find-extremes b [axis 'x])
  (match (bezier-derivative b)
    [(quadratic-segment v0 v1 v2)
     (let ([axis-proc (if (symbol=? axis 'x) vec-x vec-y)])
       (filter (lambda (x) (and (>= x 0) (<= x 1)))
               (quadratic-solutions
                (+ (axis-proc v0) (* -2 (axis-proc v1)) (axis-proc v2))
                (* 2 (- (axis-proc v1) (axis-proc v0)))
                (axis-proc v0))))]))

; (or QuadraticSegment CubicSegment) (or 'x 'y) -> (Listof Real)
; produces the times where the extremes of the segment are located
(define (find-extremes b [axis 'x])
  (bezier-segment-roots (bezier-derivative b) axis))
     
        
;; BezierSegment -> BoundingBox
;; produces the bounding box of the Bézier segment
;(define (bezier-segment-bounding-box-2 b)
;  (match b
;    [(line-segment p0 p1)
;     (line-bounding-box (cons p0 p1))]
;    [(or (struct quadratic-segment _) (struct cubic-segment _))
;     (let* ([extremes-x (find-extremes b)]
;            [extremes-y (find-extremes b 'y)]
;            [endpoints (bezier-segment-endpoints b)]
;            [points (append endpoints (map (curry point-at-time b)
;                         (append extremes-x extremes-y)))])
;       (apply combine-bounding-boxes (map point-bounding-box points)))]))



; Segment -> BoundingBox
; find the bounding box of the line connecting the endpoints
(define (bezier-endpoints-bounding-box s)
  (let ([endpoints (bezier-segment-endpoints s)])
    (line-bounding-box (cons (car endpoints) (cadr endpoints)))))

; Segment -> Boolean
; True if end points are at the extrema
(define (bezier-endpoints-at-extrema? b)
  (match b
    [(line-segment _ _) #t]
    [else  (let ([bb (bezier-endpoints-bounding-box b)])
          (andmap (lambda (v) (inside-bounding-box? v bb))
            (bezier-segment-control-points b)))]))
     
; BezierSegment -> BoundingBox
; produces the bounding box of the Bézier segment
; This version should be slightly better since it avoids
; the computation of extremes if unnecessary
(define (bezier-segment-bounding-box b)
  (match b
    [(line-segment p0 p1)
     (line-bounding-box (cons p0 p1))]
    [(or (struct quadratic-segment _) (struct cubic-segment _))
     (if (bezier-endpoints-at-extrema? b)
         (bezier-endpoints-bounding-box b)
         (let* ([extremes-x (find-extremes b)]
                [extremes-y (find-extremes b 'y)]
                [endpoints (bezier-segment-endpoints b)]
                [points (append endpoints (map (curry point-at-time b)
                                               (append extremes-x extremes-y)))])
           (apply combine-bounding-boxes (map point-bounding-box points))))]))

; BezierSegment -> Boolean
; True if the segment is clockwise
(define (bezier-segment-is-clockwise? b)
  (< (bezier-segment-signed-area b) 0))

; BezierSegment -> Real
; Produces the signed area of beziér segment.
; If the segment is counterclockwise the area is positive.
(define (bezier-segment-signed-area b)
  (match b
    [(line-segment _ _) 0]
    [(quadratic-segment (vec x0 y0) (vec x1 y1) (vec x2 y2))
     (bezier-segment-signed-area (quadratic->cubic-bezier-segment b))]                                    
    [(cubic-segment (vec x0 y0) (vec x1 y1) (vec x2 y2) (vec x3 y3))
     (* (+ (* x0 (+ (* -2 y1) (- y2) (* 3 y3)))
           (* x1 (+ (* 2 y0) (- y2) (- y3)))
           (* x2 (+ y0 y1 (* -2 y3)))
           (* x3 (+ (* -3 y0) y1 (* 2 y2))))
        (/ -3.0 20))]))

; QuadraticSegment -> CubicSegment
; Produces a Cubic Segment approximating the given Quadratic Segment
(define (quadratic->cubic-bezier-segment b)
  (match b
    [(quadratic-segment (vec x0 y0) (vec x1 y1) (vec x2 y2))
     (cubic-segment (vec x0 y0)
                    (vec (+ (* x0 1/3) (* x1 2/3))
                         (+ (* y0 1/3) (* y1 2/3)))
                    (vec (+ (* x2 1/3) (* x1 2/3))
                         (+ (* y2 1/3) (* y1 2/3)))
                    (vec x2 y2))]
    [_ (error "Object is not a valid Quadratic Bézier Segment")]))

; LineSegment -> QuadraticSegment
; Produces a Quadratic Segment representation of a line
; Offcurve control point is placed at one half of the segment length
; Useful for interpolations
(define (line->quadratic-bezier-segment l)
  (match l
  [(line-segment p0 p1)
    (quadratic-segment p0
                   (vec+ p0 (vec* (vec- p1 p0) 1/2))
                   p1)]
  [_ (error "Object is not a valid Line Segment")]  
    ))

; LineSegment -> CubicSegment
; Produces a Cubic Segment representation of a line
; Offcurve control points are placed at one third of the segment length
; Useful for interpolations
(define (line->cubic-bezier-segment l)
  (match l
  [(line-segment p0 p1)
    (cubic-segment p0
                   (vec+ p0 (vec* (vec- p1 p0) 1/3))
                   (vec+ p0 (vec* (vec- p1 p0) 2/3))
                   p1)]
  [_ (error "Object is not a valid Line Segment")]  
    ))


;;; AI-WRITTEN CODE: BEGIN (tests for the line conversions)

(module+ test
  (require rackunit)

  (test-case "line to quadratic and cubic"
    (check-equal? (line->quadratic-bezier-segment (line-segment (vec 0 0) (vec 300 -60)))
                  (quadratic-segment (vec 0 0) (vec 150 -30) (vec 300 -60)))
    (check-equal? (line->cubic-bezier-segment (line-segment (vec 0 0) (vec 300 -60)))
                  (cubic-segment (vec 0 0) (vec 100 -20) (vec 200 -40) (vec 300 -60)))
    ; the curves are at the same point as the line at every time, up to the
    ; rounding of vec; the last line has no length
    (for* ([l (list (line-segment (vec 10 20) (vec 110 -47))
                    (line-segment (vec -3.7 512.25) (vec 640.1 -0.3))
                    (line-segment (vec 50 0) (vec 50 700))
                    (line-segment (vec 5 5) (vec 5 5)))]
           [convert (list line->quadratic-bezier-segment line->cubic-bezier-segment)])
      (define c (convert l))
      (check-equal? (bezier-segment-endpoints c) (bezier-segment-endpoints l))
      (check-= (bezier-segment-length c) (bezier-segment-length l) 0.001)
      (for ([t '(0 0.1 1/3 0.5 0.75 1)])
        (check-= (vec-length (vec- (point-at-time c t) (point-at-time l t))) 0 0.0005)))
    (for ([convert (list line->quadratic-bezier-segment line->cubic-bezier-segment)])
      (check-exn #rx"not a valid Line Segment"
                 (lambda () (convert (convert (line-segment (vec 0 0) (vec 1 1)))))))))

;;; AI-WRITTEN CODE: END (tests for the line conversions)


(define cb (cubic-segment (vec 0 1000) (vec 550 1000) (vec 1000 550) (vec 1000 0)))
(define cb1 (cubic-segment (vec 0 0) (vec 0 1000) (vec 1000 1000) (vec 1000 0)))

;  (define (find-nearest s current iterations)
;    (let [(sl (segment-length s))]
;      (cond
;        [(= iterations 40) current]
;        [(< sl (* 2 precision)) current]
;        [else
;         (let [(segments (split-at-time s 0.5))]
;           (cond [(
;  (if (= l 0)
;      0
;      (let [(sl (segment-length b))]
;        (cond
;          [(< l sl)
;            (dosomething)]
;          [(= l sl) 1]
;          [else (error "The length is greater than the segment length")]))))



;; Transformations
(add-method transform 
            (method ((b line-segment?) (m trans-mat?)) 
                    (line-segment (transform (line-segment-p0 b) m)
                                  (transform (line-segment-p1 b) m))))

(add-method transform 
            (method ((b quadratic-segment?) (m trans-mat?)) 
                    (quadratic-segment (transform (quadratic-segment-p0 b) m)
                                       (transform (quadratic-segment-p1 b) m)
                                       (transform (quadratic-segment-p2 b) m))))

(add-method transform 
            (method ((b cubic-segment?) (m trans-mat?)) 
                    (cubic-segment (transform (cubic-segment-p0 b) m)
                                   (transform (cubic-segment-p1 b) m)
                                   (transform (cubic-segment-p2 b) m)
                                   (transform (cubic-segment-p3 b) m))))


(add-method translate 
            (method ((b line-segment?) (x number?) (y number?)) 
                    (line-segment (translate (line-segment-p0 b) x y)
                                  (translate (line-segment-p1 b) x y))))

(add-method translate 
            (method ((b quadratic-segment?) (x number?) (y number?)) 
                    (quadratic-segment (translate (quadratic-segment-p0 b) x y)
                                       (translate (quadratic-segment-p1 b) x y)
                                       (translate (quadratic-segment-p2 b) x y))))

(add-method translate 
            (method ((b cubic-segment?) (x number?) (y number?)) 
                    (cubic-segment (translate (cubic-segment-p0 b) x y)
                                   (translate (cubic-segment-p1 b) x y)
                                   (translate (cubic-segment-p2 b) x y)
                                   (translate (cubic-segment-p3 b) x y))))


(add-method scale 
            (method ((b line-segment?) (fx number?)) 
                    (line-segment (scale (line-segment-p0 b) fx)
                                  (scale (line-segment-p1 b) fx))))

(add-method scale 
            (method ((b quadratic-segment?) (fx number?)) 
                    (quadratic-segment (scale (quadratic-segment-p0 b) fx)
                                       (scale (quadratic-segment-p1 b) fx)
                                       (scale (quadratic-segment-p2 b) fx))))

(add-method scale 
            (method ((b cubic-segment?) (fx number?)) 
                    (cubic-segment (scale (cubic-segment-p0 b) fx)
                                   (scale (cubic-segment-p1 b) fx)
                                   (scale (cubic-segment-p2 b) fx)
                                   (scale (cubic-segment-p3 b) fx))))


(add-method scale 
            (method ((b line-segment?) (fx number?) (fy number?)) 
                    (line-segment (scale (line-segment-p0 b) fx fy)
                                  (scale (line-segment-p1 b) fx fy))))

(add-method scale 
            (method ((b quadratic-segment?) (fx number?) (fy number?)) 
                    (quadratic-segment (scale (quadratic-segment-p0 b) fx fy)
                                       (scale (quadratic-segment-p1 b) fx fy)
                                       (scale (quadratic-segment-p2 b) fx fy))))

(add-method scale 
            (method ((b cubic-segment?) (fx number?) (fy number?)) 
                    (cubic-segment (scale (cubic-segment-p0 b) fx fy)
                                   (scale (cubic-segment-p1 b) fx fy)
                                   (scale (cubic-segment-p2 b) fx fy)
                                   (scale (cubic-segment-p3 b) fx fy))))

;;; AI-WRITTEN CODE: BEGIN (rotation of the segments)

(add-method rotate 
            (method ((b line-segment?) (a number?))
                    (line-segment (rotate (line-segment-p0 b) a)
                                  (rotate (line-segment-p1 b) a))))

(add-method rotate 
            (method ((b quadratic-segment?) (a number?)) 
                    (quadratic-segment (rotate (quadratic-segment-p0 b) a)
                                       (rotate (quadratic-segment-p1 b) a)
                                       (rotate (quadratic-segment-p2 b) a))))

(add-method rotate 
            (method ((b cubic-segment?) (a number?)) 
                    (cubic-segment (rotate (cubic-segment-p0 b) a)
                                   (rotate (cubic-segment-p1 b) a)
                                   (rotate (cubic-segment-p2 b) a)
                                   (rotate (cubic-segment-p3 b) a))))

;;; AI-WRITTEN CODE: END (rotation of the segments)

(add-method skew-x 
            (method ((b line-segment?) (a number?))
                    (line-segment (skew-x (line-segment-p0 b) a)
                                  (skew-x (line-segment-p1 b) a))))

(add-method skew-x 
            (method ((b quadratic-segment?) (a number?)) 
                    (quadratic-segment (skew-x (quadratic-segment-p0 b) a)
                                       (skew-x (quadratic-segment-p1 b) a)
                                       (skew-x (quadratic-segment-p2 b) a))))

(add-method skew-x 
            (method ((b cubic-segment?) (a number?)) 
                    (cubic-segment (skew-x (cubic-segment-p0 b) a)
                                   (skew-x (cubic-segment-p1 b) a)
                                   (skew-x (cubic-segment-p2 b) a)
                                   (skew-x (cubic-segment-p3 b) a))))

(add-method skew-y 
            (method ((b line-segment?) (a number?))
                    (line-segment (skew-y (line-segment-p0 b) a)
                                  (skew-y (line-segment-p1 b) a))))

(add-method skew-y 
            (method ((b quadratic-segment?) (a number?)) 
                    (quadratic-segment (skew-y (quadratic-segment-p0 b) a)
                                       (skew-y (quadratic-segment-p1 b) a)
                                       (skew-y (quadratic-segment-p2 b) a))))

(add-method skew-y 
            (method ((b cubic-segment?) (a number?)) 
                    (cubic-segment (skew-y (cubic-segment-p0 b) a)
                                   (skew-y (cubic-segment-p1 b) a)
                                   (skew-y (cubic-segment-p2 b) a)
                                   (skew-y (cubic-segment-p3 b) a))))

(add-method reflect-x 
            (method ((b line-segment?))
                    (line-segment (reflect-x (line-segment-p0 b))
                                  (reflect-x (line-segment-p1 b)))))

(add-method reflect-x 
            (method ((b quadratic-segment?)) 
                    (quadratic-segment (reflect-x (quadratic-segment-p0 b))
                                       (reflect-x (quadratic-segment-p1 b))
                                       (reflect-x (quadratic-segment-p2 b)))))

(add-method reflect-x 
            (method ((b cubic-segment?)) 
                    (cubic-segment (reflect-x (cubic-segment-p0 b))
                                   (reflect-x (cubic-segment-p1 b))
                                   (reflect-x (cubic-segment-p2 b))
                                   (reflect-x (cubic-segment-p3 b)))))

(add-method reflect-y 
            (method ((b line-segment?))
                    (line-segment (reflect-y (line-segment-p0 b))
                                  (reflect-y (line-segment-p1 b)))))

(add-method reflect-y 
            (method ((b quadratic-segment?)) 
                    (quadratic-segment (reflect-y (quadratic-segment-p0 b))
                                       (reflect-y (quadratic-segment-p1 b))
                                       (reflect-y (quadratic-segment-p2 b)))))

(add-method reflect-y 
            (method ((b cubic-segment?)) 
                    (cubic-segment (reflect-y (cubic-segment-p0 b))
                                   (reflect-y (cubic-segment-p1 b))
                                   (reflect-y (cubic-segment-p2 b))
                                   (reflect-y (cubic-segment-p3 b)))))



 
;;; ---------------------------------------------------------------------------
;;; AI-WRITTEN CODE: BEGIN
;;; Everything from here to "AI-WRITTEN CODE: END" was written by an AI (Claude).
;;; ---------------------------------------------------------------------------

;;; Paths

; Vec Vec -> Boolean
; True if both coordinates differ by no more than precision
(define (within-precision? v1 v2)
  (match (vec- v1 v2)
    [(vec dx dy) (and (<= (abs dx) (precision))
                      (<= (abs dy) (precision)))]))

; BezierSegment Vec Vec -> BezierSegment
; Produces the segment with the endpoints replaced; control points don't change
(define (bezier-segment-with-endpoints s start end)
  (list->bezier-segment
   (append (list start) (bezier-segment-control-points s) (list end))))

; Path
; (path (Listof BezierSegment) Boolean)
; A path is a non-empty list of consecutive segments of any type: every segment
; starts where the previous one ends. In a closed path the last segment also
; ends where the first one starts.
; The endpoints are checked every time a path is constructed: endpoints within
; precision are snapped together, otherwise an error is raised.
; Example
; (path (list (line-segment (vec 0 0) (vec 100 0))
;             (quadratic-segment (vec 100 0) (vec 100 100) (vec 0 0)))
;       #t)
(struct path (segments closed?)
  #:transparent
  #:guard (lambda (segments closed? name)
            (unless (and (pair? segments)
                         (list? segments)
                         (andmap bezier-segment? segments))
              (raise-argument-error name "non-empty list of Bezier segments" segments))
            (unless (boolean? closed?)
              (raise-argument-error name "boolean?" closed?))
            (values (join-segments segments closed? name) closed?)))

; Contract for the closed paths
(define closed-path/c
  (flat-named-contract 'closed-path/c (lambda (p) (and (path? p) (path-closed? p)))))

; (Listof BezierSegment) Boolean Symbol -> (Listof BezierSegment)
; Produces the segments with the shared endpoints snapped together.
; The end of a segment is kept and the start of the next one moves to it; in a
; closed path the end of the last segment moves to the start of the first one.
(define (join-segments segments closed? name)
  (define starts (map (compose first bezier-segment-endpoints) segments))
  (define ends (map (compose second bezier-segment-endpoints) segments))
  (define (check end start i)
    (unless (within-precision? end start)
      (error name "segment ~a ends at ~a but the next segment starts at ~a" i end start)))
  (for ([end ends] [start (cdr starts)] [i (in-naturals)])
    (check end start i))
  (when closed?
    (check (last ends) (first starts) (- (length segments) 1)))
  (map bezier-segment-with-endpoints
       segments
       (cons (first starts) (drop-right ends 1))
       (if closed?
           (append (drop-right ends 1) (list (first starts)))
           ends)))

; Path -> (Listof Vec)
; Produces the nodes (the oncurve points) of the path.
; In a closed path the first node is not repeated at the end
(define (path-nodes p)
  (define starts (map (compose first bezier-segment-endpoints) (path-segments p)))
  (if (path-closed? p)
      starts
      (append starts (cdr (bezier-segment-endpoints (last (path-segments p)))))))

; Path Natural Vec -> Path
; Moves the node with the given index (see path-nodes) to v, updating both the
; segments that share it. Control points don't change
(define (path-move-node p i v)
  (define nodes (path-nodes p))
  (unless (and (exact-nonnegative-integer? i) (< i (length nodes)))
    (raise-argument-error 'path-move-node "index of a node in the path" i))
  (define moved (list-set nodes i v))
  (define-values (starts ends)
    (if (path-closed? p)
        (values moved (append (cdr moved) (list (car moved))))
        (values (drop-right moved 1) (cdr moved))))
  (path (map bezier-segment-with-endpoints (path-segments p) starts ends)
        (path-closed? p)))

; Path -> Real
; Produces the length of the path
(define (path-length p)
  (apply + (map bezier-segment-length (path-segments p))))

; Path Natural Real -> (Listof (or Path #f))
; Splits the path at time t (0 <= t <= 1) of the segment with index i.
; An open path produces a list of two open paths; as in split-at-time, the first
; or the second is #f when the path is split at its start or at its end.
; A closed path produces a list with one open path, which starts and ends at the
; split point
(define (path-split-at-time p i t)
  (define segments (path-segments p))
  (unless (and (exact-nonnegative-integer? i) (< i (length segments)))
    (raise-argument-error 'path-split-at-time "index of a segment in the path" i))
  (unless (and (real? t) (<= 0 t 1))
    (raise-argument-error 'path-split-at-time "real number between 0 and 1" t))
  (define-values (before from-i) (split-at segments i))
  ; split-at-time only recognizes the exact numbers 0 and 1
  (define parts (split-at-time (car from-i) (cond [(= t 0) 0] [(= t 1) 1] [else t])))
  (define left (append before (filter values (list (first parts)))))
  (define right (append (filter values (list (second parts))) (cdr from-i)))
  (define (open-path segments)
    (and (pair? segments) (path segments #f)))
  (if (path-closed? p)
      (list (open-path (append right left)))
      (list (open-path left) (open-path right))))

; BezierSegment (or 'x 'y) -> (Listof Real)
; Like find-extremes but produces an empty list for lines
(define (segment-extreme-times s axis)
  (if (line-segment? s)
      null
      (find-extremes s axis)))

; Path (or 'x 'y) -> (Listof (cons Natural Real))
; Produces the extremes of the curves in the path, each one as the index of the
; segment and the time in that segment (the arguments of path-split-at-time).
; An extreme on a node shared by two curves is listed once for each curve
(define (path-find-extremes p [axis 'x])
  (for*/list ([(s i) (in-indexed (path-segments p))]
              [t (segment-extreme-times s axis)])
    (cons i t)))

; BezierSegment -> (Listof (cons Real (Listof (or 'x 'y))))
; Produces the times where the segment has an extreme, in growing order and without
; the endpoints; each time comes with the axes that have the extreme there
(define (segment-extreme-cuts s)
  (define xs (segment-extreme-times s 'x))
  (define ys (segment-extreme-times s 'y))
  (for/list ([t (sort (remove-duplicates (append xs ys) =) <)]
             #:when (< 0 t 1))
    (cons t (append (if (memv t xs) '(x) null)
                    (if (memv t ys) '(y) null)))))

; (or QuadraticSegment CubicSegment) Real (Listof (or 'x 'y)) -> (List BezierSegment BezierSegment)
; Like split-at-time, for a time (0 < t < 1) where the segment has an extreme on
; the given axes. The tangent there is vertical (extreme on x) or horizontal
; (extreme on y): the control points next to the split are aligned with it
; exactly, because the coordinates of a Vec are rounded
(define (split-at-extreme s t axes)
  (match-define (list left right) (split-at-time s t))
  (define node (second (bezier-segment-endpoints left)))
  (define (align s i)
    (define points (bezier-segment->list s))
    (define v (list-ref points i))
    (list->bezier-segment
     (list-set points i (vec (vec-x (if (memq 'x axes) node v))
                             (vec-y (if (memq 'y axes) node v))))))
  (list (align left (- (length (bezier-segment->list left)) 2))
        (align right 1)))

; BezierSegment -> Boolean
; True if all the points of the segment are the same point, within precision
(define (segment-collapsed? s)
  (define points (bezier-segment->list s))
  (andmap (lambda (v) (within-precision? v (car points))) (cdr points)))

; BezierSegment -> Path
; Splits the segment at its extremes on both axes and produces an open path, whose
; segments have the same type as the given one and extremes only at their endpoints.
; A segment without extremes between its endpoints (a line, for example) produces
; a path with that segment only.
; An extreme so close to an endpoint, or to another extreme, that the part between
; them would be a single point doesn't split the segment.
; Example
; (bezier-segment-split-at-extrema (quadratic-segment (vec 0 0) (vec 50 100) (vec 100 0)))
; -> (path (list (quadratic-segment (vec 0 0) (vec 25 50) (vec 50 50))
;                (quadratic-segment (vec 50 50) (vec 75 50) (vec 100 0)))
;          #f)
(define (bezier-segment-split-at-extrema s)
  ; start is the time, in the given segment, where the part still to split begins
  (let loop ([rest s] [start 0] [cuts (segment-extreme-cuts s)] [done null])
    (match cuts
      [(list) (path (reverse (cons rest done)) #f)]
      [(cons (cons t axes) others)
       (match-define (list left right)
         (split-at-extreme rest (/ (- t start) (- 1 start)) axes))
       (if (or (segment-collapsed? left) (segment-collapsed? right))
           (loop rest start others done)
           (loop right t others (cons left done)))])))

; Path -> Path
; Splits every segment of the path at its extremes on both axes (see
; bezier-segment-split-at-extrema). The nodes of the given path are kept, and a
; closed path stays closed
(define (path-split-at-extrema p)
  (path (append-map (compose path-segments bezier-segment-split-at-extrema)
                    (path-segments p))
        (path-closed? p)))

; Path -> BoundingBox
; Produces the bounding box of the path
(define (path-bounding-box p)
  (define extremes
    (for*/list ([s (path-segments p)]
                [axis '(x y)]
                [t (segment-extreme-times s axis)])
      (point-at-time s t)))
  (apply combine-bounding-boxes
         (map point-bounding-box (append (path-nodes p) extremes))))

; Path (BezierSegment -> BezierSegment) -> Path
; Produces the path with every segment replaced by the result of f
(define (path-map-segments f p)
  (path (map f (path-segments p)) (path-closed? p)))

;; Transformations of a path, the same as for vectors and segments. All the
;; points are transformed, control points included, and the order of the
;; segments doesn't change: so a reflection, or a scale with one negative
;; factor, turns a clockwise path into a counterclockwise one.
;; To transform around a point different from the origin use the macros in
;; geometric-generic.rkt, for example (rotate. p from (100 50) (/ pi 2))
(add-method transform
            (method ((p path?) (m trans-mat?))
                    (path-map-segments (lambda (s) (transform s m)) p)))

(add-method translate
            (method ((p path?) (x number?) (y number?))
                    (path-map-segments (lambda (s) (translate s x y)) p)))

(add-method scale
            (method ((p path?) (fx number?))
                    (path-map-segments (lambda (s) (scale s fx)) p)))

(add-method scale
            (method ((p path?) (fx number?) (fy number?))
                    (path-map-segments (lambda (s) (scale s fx fy)) p)))

(add-method rotate
            (method ((p path?) (a number?))
                    (path-map-segments (lambda (s) (rotate s a)) p)))

(add-method skew-x
            (method ((p path?) (a number?))
                    (path-map-segments (lambda (s) (skew-x s a)) p)))

(add-method skew-y
            (method ((p path?) (a number?))
                    (path-map-segments (lambda (s) (skew-y s a)) p)))

(add-method reflect-x
            (method ((p path?))
                    (path-map-segments reflect-x p)))

(add-method reflect-y
            (method ((p path?))
                    (path-map-segments reflect-y p)))

; PathPoint
; (path-point Vec Boolean)
; A point of an outline marked as oncurve or offcurve
(struct path-point (position on-curve?)
  #:transparent)

; Path -> (Listof PathPoint)
; Produces the points of the path marked as oncurve or offcurve.
; In a closed path the first point is not repeated at the end
(define (path->points p)
  (define points
    (cons (path-point (first (path-nodes p)) #t)
          (append*
           (for/list ([s (path-segments p)])
             (append (map (lambda (v) (path-point v #f)) (bezier-segment-control-points s))
                     (list (path-point (second (bezier-segment-endpoints s)) #t)))))))
  (if (path-closed? p) (drop-right points 1) points))

; (Listof PathPoint) Boolean Boolean -> Path
; Produces a path from a list of marked points.
; Between two oncurve points there can be no offcurve points (line), one
; (quadratic) or two (cubic).
; If quadratic? is true every curve is quadratic, as in TrueType: the oncurve
; point implied between two consecutive offcurve points is added.
; A closed path can start with an offcurve point, an open path can't
(define (points->path points closed? #:quadratic? [quadratic? #f])
  (define explicit (if quadratic? (add-implied-points points closed?) points))
  (define-values (leading from-node)
    (splitf-at explicit (negate path-point-on-curve?)))
  (when (null? from-node)
    (error 'points->path "the path needs at least one oncurve point"))
  (when (and (not closed?) (pair? leading))
    (error 'points->path "an open path can't start with an offcurve point"))
  ; a closed path is rotated to start from a node, which is repeated at the end
  (define ordered
    (if closed?
        (append from-node leading (list (car from-node)))
        from-node))
  (when (null? (cdr explicit))
    (error 'points->path "the path needs at least two points"))
  (path (let loop ([start (car ordered)] [others (cdr ordered)])
          (define-values (off from-end) (splitf-at others (negate path-point-on-curve?)))
          (when (null? from-end)
            (error 'points->path "an open path can't end with an offcurve point"))
          (when (> (length off) 2)
            (error 'points->path "more than two consecutive offcurve points after ~a"
                   (path-point-position start)))
          (define segment
            (list->bezier-segment
             (map path-point-position (append (list start) off (list (car from-end))))))
          (if (null? (cdr from-end))
              (list segment)
              (cons segment (loop (car from-end) (cdr from-end)))))
        closed?))

; (Listof PathPoint) Boolean -> (Listof PathPoint)
; Adds the oncurve point implied halfway between consecutive offcurve points.
; In a closed path the last point and the first one are consecutive
(define (add-implied-points points closed?)
  (define (implied p1 p2)
    (if (or (path-point-on-curve? p1) (path-point-on-curve? p2))
        null
        (list (path-point (vec* (vec+ (path-point-position p1) (path-point-position p2)) 1/2)
                          #t))))
  (if (null? points)
      null
      (append*
       (for/list ([p1 points]
                  [p2 (append (cdr points) (list (and closed? (car points))))])
         (cons p1 (if p2 (implied p1 p2) null))))))

; Tests for the paths, run with: raco test beziers.rkt
(module+ test
  (require rackunit)

  (define (on x y) (path-point (vec x y) #t))
  (define (off x y) (path-point (vec x y) #f))
  (define line (line-segment (vec 0 0) (vec 100 0)))
  (define quad (quadratic-segment (vec 100 0) (vec 200 0) (vec 200 100)))
  (define cubic (cubic-segment (vec 200 100) (vec 200 200) (vec 0 200) (vec 0 0)))
  (define open (path (list line quad) #f))
  (define closed (path (list line quad cubic) #t))

  (test-case "endpoints are snapped within precision and rejected otherwise"
    (define near (line-segment (vec 100.0001 0) (vec 0 0.0001)))
    (check-equal? (path (list line near) #t)
                  (path (list line (line-segment (vec 100 0) (vec 0 0))) #t))
    (check-exn #rx"segment 0 ends at"
               (lambda () (path (list line (line-segment (vec 100.0002 0) (vec 0 0))) #f)))
    (check-exn #rx"segment 1 ends at" (lambda () (path (list line quad) #t)))
    (parameterize ([precision 1])
      (check-not-exn (lambda () (path (list line (line-segment (vec 101 0) (vec 0 0))) #f))))
    (check-exn exn:fail:contract? (lambda () (path null #f)))
    (check-exn exn:fail:contract? (lambda () (path (list (vec 0 0)) #f)))
    (check-exn exn:fail:contract? (lambda () (path (list line) 'yes))))

  (test-case "nodes"
    (check-equal? (path-nodes open) (list (vec 0 0) (vec 100 0) (vec 200 100)))
    (check-equal? (path-nodes closed) (list (vec 0 0) (vec 100 0) (vec 200 100)))
    (check-equal? (path-segments (path-move-node open 1 (vec 50 50)))
                  (list (line-segment (vec 0 0) (vec 50 50))
                        (quadratic-segment (vec 50 50) (vec 200 0) (vec 200 100))))
    (check-equal? (path-segments (path-move-node closed 0 (vec -10 0)))
                  (list (line-segment (vec -10 0) (vec 100 0))
                        quad
                        (cubic-segment (vec 200 100) (vec 200 200) (vec 0 200) (vec -10 0))))
    (check-equal? (last (path-nodes (path-move-node open 2 (vec 7 7)))) (vec 7 7))
    (check-exn exn:fail:contract? (lambda () (path-move-node closed 3 (vec 0 0)))))

  (test-case "a closed path can be a single curve"
    (define loop (path (list (cubic-segment (vec 0 0) (vec 100 100) (vec -100 100) (vec 0 0))) #t))
    (check-equal? (path-nodes loop) (list (vec 0 0)))
    (check-equal? (path-nodes (path-move-node loop 0 (vec 0 -5))) (list (vec 0 -5)))
    (check-equal? (points->path (path->points loop) #t) loop))

  (test-case "length"
    (check-= (path-length (points->path (list (on 0 0) (on 30 0) (on 30 40)) #t)) 120 1e-9)
    (check-= (path-length closed)
             (+ 100 (bezier-segment-length quad) (bezier-segment-length cubic)) 1e-9))

  (test-case "split"
    (for* ([i 2] [t '(0.25 0.5 1/3)])
      (define parts (path-split-at-time open i t))
      (check-equal? (last (path-nodes (first parts))) (first (path-nodes (second parts))))
      (check-= (+ (path-length (first parts)) (path-length (second parts)))
               (path-length open) 0.01))
    (for ([t '(0 0.0)])
      (check-equal? (path-split-at-time open 0 t) (list #f open)))
    (for ([t '(1 1.0)])
      (check-equal? (path-split-at-time open 1 t) (list open #f))
      (check-equal? (path-split-at-time open 0 t)
                    (list (path (list line) #f) (path (list quad) #f))))
    (define opened (path-split-at-time closed 2 0.5))
    (check-equal? (length opened) 1)
    (check-false (path-closed? (first opened)))
    (check-equal? (length (path-segments (first opened))) 4)
    (check-equal? (first (path-nodes (first opened))) (point-at-time cubic 0.5))
    (check-equal? (last (path-nodes (first opened))) (point-at-time cubic 0.5))
    (check-= (path-length (first opened)) (path-length closed) 0.01)
    (check-exn exn:fail:contract? (lambda () (path-split-at-time open 2 0.5)))
    (check-exn exn:fail:contract? (lambda () (path-split-at-time open 0 1.5))))

  ; checks that two paths have the same structure and the same points, up to rounding
  (define (check-path p1 p2)
    (define points1 (path->points p1))
    (define points2 (path->points p2))
    (check-equal? (path-closed? p1) (path-closed? p2))
    (check-equal? (map path-point-on-curve? points1) (map path-point-on-curve? points2))
    (for ([a points1] [b points2])
      (check-= (vec-length (vec- (path-point-position a) (path-point-position b))) 0 0.001)))

  (test-case "transformations"
    ; the points of the path, moved one by one with f
    (define (move-points p f)
      (points->path (for/list ([pt (path->points p)])
                      (path-point (f (path-point-position pt)) (path-point-on-curve? pt)))
                    (path-closed? p)))
    ; the expected coordinates are written out instead of calling the methods of vec
    (define (moved p fx fy)
      (move-points p (lambda (v) (vec (fx (vec-x v) (vec-y v)) (fy (vec-x v) (vec-y v))))))
    (for ([p (list open closed)])
      (check-equal? (translate p 10 -20)
                    (moved p (lambda (x y) (+ x 10)) (lambda (x y) (- y 20))))
      (check-equal? (scale p 2) (moved p (lambda (x y) (* 2 x)) (lambda (x y) (* 2 y))))
      (check-equal? (scale p 2 1/2) (moved p (lambda (x y) (* 2 x)) (lambda (x y) (/ y 2))))
      (check-equal? (reflect-x p) (moved p (lambda (x y) (- x)) (lambda (x y) y)))
      (check-equal? (reflect-y p) (moved p (lambda (x y) x) (lambda (x y) (- y))))
      (check-path (rotate p (/ pi 2)) (moved p (lambda (x y) (- y)) (lambda (x y) x)))
      (check-path (skew-x p (/ pi 4)) (moved p (lambda (x y) (- x y)) (lambda (x y) y)))
      (check-path (skew-y p (/ pi 4)) (moved p (lambda (x y) x) (lambda (x y) (+ x y))))
      (check-equal? (transform p (trans-mat 1 2 3 4 5 6))
                    (moved p (lambda (x y) (+ x (* 2 y) 5)) (lambda (x y) (+ (* 3 x) (* 4 y) 6))))
      (check-path (rotate. p from (100 50) (/ pi 2))
                  (moved p (lambda (x y) (- 150 y)) (lambda (x y) (- x 50))))
      ; at any angle the shape doesn't change
      (check-= (path-length (rotate p 0.7)) (path-length p) 0.01)))

  (test-case "transformations with a matrix"
    (define identity-matrix (scale-matrix 1))
    (for ([p (list open closed)])
      (check-path (transform p (rotation-matrix 0.7)) (rotate p 0.7))
      (check-path (transform p (skew-x identity-matrix 0.3)) (skew-x p 0.3))
      (check-path (transform p (skew-y identity-matrix 0.3)) (skew-y p 0.3))
      ; a combined matrix gives the same path as the single steps
      (define m (translate (rotate (scale (translate identity-matrix 30 -10) 2 3) 0.7) 5 6))
      (check-path (transform p m)
                  (translate (rotate (scale (translate p 30 -10) 2 3) 0.7) 5 6))))

  (test-case "extremes and bounding box"
    (check-equal? (path-find-extremes (path (list line) #f)) null)
    (define arch (path (list line (cubic-segment (vec 100 0) (vec 100 100) (vec 0 100) (vec 0 0))) #t))
    (check-equal? (path-find-extremes arch 'y) (list (cons 1 1/2)))
    (check-equal? (path-bounding-box arch) (cons (vec 0 0) (vec 100 75)))
    ; evenly spaced coordinates on one axis
    (define even-x (cubic-segment (vec 0 0) (vec 100 300) (vec 200 -300) (vec 300 0)))
    (define even-y (cubic-segment (vec 0 0) (vec 300 100) (vec -300 200) (vec 0 300)))
    (check-equal? (find-extremes even-x 'x) null)
    (check-equal? (find-extremes even-y 'y) null)
    (check-equal? (length (find-extremes even-y 'x)) 2)
    (define even (path (list even-x) #f))
    (for ([s (list even-x even-y)])
      (check-equal? (bezier-segment-bounding-box s) (path-bounding-box (path (list s) #f))))
    (check-equal? (path-find-extremes even 'x) null)
    (check-equal? (length (path-find-extremes even 'y)) 2)
    ; compared with many points along the curves
    (for ([p (list open closed arch even)])
      (define bb (path-bounding-box p))
      (define sampled
        (apply combine-bounding-boxes
               (map point-bounding-box
                    (append-map (lambda (s) (bezier-segment-polygonize s 1000)) (path-segments p)))))
      (for ([side (list bounding-box-min-x bounding-box-min-y bounding-box-max-x bounding-box-max-y)])
        (check-= (side bb) (side sampled) 0.01))))

  (test-case "split at extrema"
    (define split bezier-segment-split-at-extrema)
    ; no extremes between the endpoints: the segment doesn't change
    (for ([s (list line quad
                   (cubic-segment (vec 0 0) (vec 0 55) (vec 45 100) (vec 100 100))
                   (cubic-segment (vec 0.0 0.0) (vec 0.0 55.5) (vec 45.5 100.5) (vec 100.5 100.5)))])
      (check-equal? (split s) (path (list s) #f)))
    (check-equal? (split (quadratic-segment (vec 0 0) (vec 50 100) (vec 100 0)))
                  (path (list (quadratic-segment (vec 0 0) (vec 25 50) (vec 50 50))
                              (quadratic-segment (vec 50 50) (vec 75 50) (vec 100 0)))
                        #f))
    ; extremes on both axes, at different times and at the same time (a cusp)
    (define bulge (cubic-segment (vec 0 0) (vec -40 80) (vec 160 120) (vec 100 0)))
    (define s-shape (cubic-segment (vec 0 0) (vec 150 100) (vec -50 -100) (vec 100 20)))
    (define both (quadratic-segment (vec 0 0) (vec 120 100) (vec 60 -40)))
    (define cusp (cubic-segment (vec 0 0) (vec 100 100) (vec 0 100) (vec 100 0)))
    (define (check-extremes-at-endpoints p)
      (for* ([s (path-segments p)] [axis (list vec-x vec-y)])
        (define ends (map axis (bezier-segment-endpoints s)))
        (for ([v (bezier-segment-polygonize s 50)])
          (check-true (<= (- (apply min ends) 0.001) (axis v) (+ (apply max ends) 0.001))))))
    (for ([s (list bulge s-shape both cusp)] [n '(4 5 3 2)])
      (define p (split s))
      (check-false (path-closed? p))
      (check-equal? (length (path-segments p)) n)
      (check-extremes-at-endpoints p)
      ; the tangents at the extremes are exactly horizontal or vertical
      (check-true (andmap bezier-endpoints-at-extrema? (path-segments p)))
      ; the shape is the same: the points of the given segment are on the parts
      (check-equal? (bezier-segment-endpoints s)
                    (list (first (path-nodes p)) (last (path-nodes p))))
      ; (the length of a segment with a cusp is less accurate)
      (check-= (path-length p) (bezier-segment-length s) 0.2)
      (for ([t '(0.1 0.3 0.45 0.7 0.9)])
        (check-true (ormap (lambda (part) (not (nan? (time-at-point part (point-at-time s t)))))
                           (path-segments p))))
      ; there is nothing more to split
      (check-equal? (path-split-at-extrema p) p))
    ; paths
    (for ([p (list open closed (path (list bulge (line-segment (vec 100 0) (vec 0 0))) #t))]
          [n '(2 4 5)])
      (define result (path-split-at-extrema p))
      (check-equal? (path-closed? result) (path-closed? p))
      (check-equal? (length (path-segments result)) n)
      (check-true (andmap (lambda (v) (and (member v (path-nodes result)) #t)) (path-nodes p)))
      (check-extremes-at-endpoints result)
      (check-= (path-length result) (path-length p) 0.1)
      (check-equal? (path-split-at-extrema result) result)))

  (test-case "time for length and regular polygons"
    (check-equal? (time-for-length line 25) 1/4)
    (check-= (time-for-length quad (bezier-segment-length quad)) 1 0.001)
    (define dot (line-segment (vec 1 1) (vec 1 1)))
    (check-equal? (bezier-segment-polygonize-regular dot 2) (make-list 3 (vec 1 1)))
    (check-equal? (bezier-segment-polygonize-regular line 4)
                  (list (vec 0 0) (vec 25 0) (vec 50 0) (vec 75 0) (vec 100 0)))
    (for* ([s (list line quad cubic (scale cubic 1/100))] [n '(1 2 7 12)])
      (define points (bezier-segment-polygonize-regular s n))
      (check-equal? (length points) (+ n 1))
      ; the parts of the curve between the points have the same length
      (for ([v points] [i (in-naturals)])
        (define t (time-at-point s v))
        (check-= (cond [(= i 0) 0]
                       [(= i n) (bezier-segment-length s)]
                       [else (bezier-segment-length (first (split-at-time s t)))])
                 (* i (/ (bezier-segment-length s) n))
                 (/ (bezier-segment-length s) 500)))))

  (test-case "time at point"
    (define (check-time s t)
      (check-= (time-at-point s (point-at-time s t)) t 0.001))
    (define segments
      (list (line-segment (vec 0 0) (vec 100 50))
            (line-segment (vec 5 0) (vec 5 100))
            (line-segment (vec 0 5) (vec 100 5))
            quad
            (quadratic-segment (vec 5 0) (vec 5 20) (vec 5 100))
            (quadratic-segment (vec 0 5) (vec 20 5) (vec 100 5))
            (quadratic-segment (vec 0 0) (vec 10 20) (vec 20 40))
            cubic
            (cubic-segment (vec 5 0) (vec 5 20) (vec 5 50) (vec 5 100))
            (cubic-segment (vec 0 0) (vec 100 300) (vec 200 -300) (vec 300 0))))
    (for* ([s segments] [t '(0 0.1 1/3 0.5 0.77 1)])
      (check-time s t))
    (for ([s segments])
      (check-true (nan? (time-at-point s (vec 500 500)))))
    ; on the line or on the curve, but beyond the end
    (check-true (nan? (time-at-point (first segments) (vec 200 100))))
    (check-true (nan? (time-at-point (fifth segments) (vec 5 101))))
    ; all the points coincide
    (define dot (line-segment (vec 1 1) (vec 1 1)))
    (check-equal? (time-at-point dot (vec 1 1)) 0)
    (check-true (nan? (time-at-point dot (vec 2 1)))))

  (test-case "marked points"
    (define points
      (list (on 0 0) (on 100 0) (off 200 0) (on 200 100) (off 200 200) (off 0 200)))
    (check-equal? (points->path points #t) closed)
    (check-equal? (path->points closed) points)
    (check-equal? (points->path (path->points open) #f) open)
    ; a closed path that starts with offcurve points
    (check-equal? (points->path (append (drop points 4) (take points 4)) #t) closed)
    (check-exn #rx"can't start" (lambda () (points->path (list (off 0 0) (on 1 1)) #f)))
    (check-exn #rx"can't end" (lambda () (points->path (list (on 0 0) (off 1 1)) #f)))
    (check-exn #rx"at least one" (lambda () (points->path (list (off 0 0) (off 1 1)) #t)))
    (check-exn #rx"at least one" (lambda () (points->path null #t)))
    (check-exn #rx"at least two" (lambda () (points->path (list (on 0 0)) #t)))
    (check-exn #rx"more than two"
               (lambda () (points->path (list (on 0 0) (off 1 0) (off 2 0) (off 3 0) (on 4 0)) #f))))

  (test-case "TrueType quadratics"
    (check-equal? (path-segments
                   (points->path (list (on 0 0) (off 0 50) (off 100 50) (on 100 0)) #f
                                 #:quadratic? #t))
                  (list (quadratic-segment (vec 0 0) (vec 0 50) (vec 50 50))
                        (quadratic-segment (vec 50 50) (vec 100 50) (vec 100 0))))
    ; no oncurve points at all
    (define round
      (points->path (list (off 0 0) (off 100 0) (off 100 100) (off 0 100)) #t #:quadratic? #t))
    (check-equal? (path-nodes round) (list (vec 50 0) (vec 100 50) (vec 50 100) (vec 0 50)))
    (check-equal? (path-bounding-box round) (cons (vec 0 0) (vec 100 100)))
    (check-equal? (points->path (path->points round) #t) round)))

;;; ---------------------------------------------------------------------------
;;; AI-WRITTEN CODE: END
;;; ---------------------------------------------------------------------------

;;; ---------------------------------------------------------------------------
;;; Boolean operations
;;; AI-MODIFIED CODE: BEGIN
;;; Penti's original code for the Boolean operations, restored and adapted by an
;;; AI (Claude) to work with the path struct. The names of the original functions
;;; are kept where the function does the same work; the comments that begin with
;;; "Changed" and "New" say what is different.
;;; ---------------------------------------------------------------------------

; -> Real
; New: the distance under which two positions are the same point for the Boolean
; operations. It replaces the fixed distances of 1 and 3 units
(define (boolean-tolerance) (* 100 (precision)))

; Vec Vec Real -> Boolean
(define (near? v1 v2 tolerance)
  (<= (vec-length (vec- v1 v2)) tolerance))

; BezierSegment -> Vec
; produce the start point of the segment
(define (start-point s)
  (first (bezier-segment-endpoints s)))

; BezierSegment -> Vec
; produce the end point of the segment
(define (end-point s)
  (second (bezier-segment-endpoints s)))

;;; Direction of the paths

; Path -> Real
; produce the signed area of a closed path (positive if counter-clockwise).
; Changed: the area is exact, the curves are not reduced to polygons
(define (path-signed-area p)
  (define nodes (path-nodes p))
  (+ (signed-polygonal-area (append nodes (list (first nodes))))
     (apply + (map bezier-segment-signed-area (path-segments p)))))

; Path -> Path
(define (path-reverse p)
  (path (reverse (map bezier-segment-reverse (path-segments p)))
        (path-closed? p)))

; Path -> Boolean
; check if the orientation of a closed path is clockwise
(define (clockwise? p)
  (< (path-signed-area p) 0))

; Path -> Path
; produces a new clockwise path
(define (clockwise p)
  (if (clockwise? p) p (path-reverse p)))

; Path -> Path
; produces a new counter-clockwise path
(define (c-clockwise p)
  (if (clockwise? p) (path-reverse p) p))

;;; Points inside a path

; Real BezierSegment -> (listOf Real)
; produce the x coordinates where the segment crosses the horizontal line y=h.
; Changed: the segment is divided at its vertical extremes, and a part crosses
; the line only when it goes from one side to the other. A node on the line is
; counted once, and a curve that only touches the line is not counted
(define (segment-intersect-hor h s)
  (define points (bezier-segment->list s))
  (define xs (map vec-x points))
  (define ys (map vec-y points))
  (define (above? t) (> (bezier-value ys t) h))
  (define times
    (append '(0) (sort (filter (lambda (t) (< 0 t 1)) (segment-extreme-times s 'y)) <) '(1)))
  (for/list ([t0 times]
             [t1 (cdr times)]
             #:unless (eq? (above? t0) (above? t1)))
    (define-values (lower upper)
      (for/fold ([lower t0] [upper t1])
                ([_ 50])
        (define middle (/ (+ lower upper) 2.0))
        (if (eq? (above? middle) (above? t0))
            (values middle upper)
            (values lower middle))))
    (bezier-value xs lower)))

; Vec Path -> Boolean
; true if the point represented by vec is inside the closed path
(define (point-inside-path? v p)
  (odd? (for*/sum ([s (path-segments p)]
                   [x (segment-intersect-hor (vec-y v) s)])
          (if (< x (vec-x v)) 1 0))))

; BezierSegment Path -> Boolean
; True if the segment, that doesn't cross the path, is inside the closed path.
; Changed: when the midpoint touches the path another point is used
(define (midpoint-inside? s p)
  (define (touches-path? v)
    (ormap (lambda (other) (on-segment? other v (boolean-tolerance)))
           (path-segments p)))
  (define points
    (map (lambda (t) (point-at-time s t)) '(0.5 0.3 0.7 0.15 0.85)))
  (point-inside-path? (or (findf (negate touches-path?) points) (first points))
                      p))

;;; Intersections

; BezierSegment Vec Real -> (or Real #f)
; New: like time-at-point but with the given tolerance, produces #f if the point
; is not on the segment
(define (time-near-point s v tolerance)
  (define (outside? low high n)
    (or (< n (- low tolerance)) (> n (+ high tolerance))))
  (match (points-bounding-box (bezier-segment->list s))
    [(cons (vec x0 y0) (vec x1 y1))
     (cond [(or (outside? x0 x1 (vec-x v)) (outside? y0 y1 (vec-y v))) #f]
           [else
            (define t ((if (line-segment? s) line-time-at-point curve-time-at-point)
                       s v tolerance))
            (if (nan? t) #f t)])]))

; BezierSegment Vec Real -> Boolean
(define (on-segment? s v tolerance)
  (and (time-near-point s v tolerance) #t))

; (listof Vec) -> BoundingBox
(define (points-bounding-box vs)
  (define xs (map vec-x vs))
  (define ys (map vec-y vs))
  (cons (vec (apply min xs) (apply min ys))
        (vec (apply max xs) (apply max ys))))

; BezierSegment BezierSegment -> Boolean
; New: True if the segments, that have the same endpoints, follow the same line
(define (same-segment? s1 s2)
  (and (or (and (vec= (start-point s1) (start-point s2))
                (vec= (end-point s1) (end-point s2)))
           (and (vec= (start-point s1) (end-point s2))
                (vec= (end-point s1) (start-point s2))))
       (andmap (lambda (t)
                 (on-segment? s2 (point-at-time s1 t) (* 2 (boolean-tolerance))))
               '(0.25 0.5 0.75))))

; BezierSegment BezierSegment -> Boolean
; New: True if the segments are the same and also go in the same direction
(define (same-direction? s1 s2)
  (and (same-segment? s1 s2)
       (if (vec= (start-point s1) (end-point s1))
           ; a single curve that closes on itself
           (eq? (bezier-segment-is-clockwise? s1) (bezier-segment-is-clockwise? s2))
           (vec= (start-point s1) (start-point s2)))))

; (listof BezierSegment) (listof BezierSegment) -> (listOf Vec)
; produce the intersections between the segments of two lists, for example the
; segments of two paths (see segment-intersections). Every point is listed once
(define (bezier-intersections ss1 ss2)
  (remove-duplicates-positions
   (append* (for*/list ([a ss1] [b ss2])
              (segment-intersections a b)))))

; (listof Vec) -> (listof Vec)
; remove duplicates vectors or vectors very close
(define (remove-duplicates-positions lov [ts (boolean-tolerance)])
  (define (--remove-1 v1 vs)
    (filter (lambda (v) (> (vec-length (vec- v v1)) ts))
            vs))
  (define (--remove-2 lov acc)
    (if (null? lov)
        acc
        (let ([v1 (car lov)]
              [vs (cdr lov)])
          (--remove-2 (--remove-1 v1 vs) (cons v1 acc)))))
  (reverse (--remove-2 lov null)))

; BezierSegment -> Boolean
; New: True if the segment can be replaced by the line between its endpoints.
; A segment much smaller than the tolerance is always flat: around a sharp turn the
; coordinates are rounded and dividing it again would never make it a line
(define (flat? s)
  (define chord (line-segment (start-point s) (end-point s)))
  (define small (/ (boolean-tolerance) 10))
  (or (andmap (lambda (v) (on-segment? chord v (* 2 (precision))))
              (bezier-segment-control-points s))
      (match (points-bounding-box (bezier-segment->list s))
        [(cons (vec x0 y0) (vec x1 y1))
         (and (<= (- x1 x0) small) (<= (- y1 y0) small))])))

; Contact
; (contact Real Vec Boolean)
; New: a point where two segments meet, with its time on the first segment.
; endpoint? is true if the point is an endpoint of one of the segments
(struct contact (time position endpoint?))

; BezierSegment BezierSegment -> (listOf Vec)
; produce a list of intersections between two bezier segments, ordered from the
; start to the end of the first one.
; Changed: every intersection is listed once, also where the segments only touch.
; If the segments share a part of their line, the points are the two ends of
; that part. Points closer than the tolerance are the same point
(define (segment-intersections s1 s2)
  (define tolerance (boolean-tolerance))
  ; True if s1 follows s2 all the way between the two contacts
  (define (together? c1 c2)
    (andmap (lambda (v) (on-segment? s2 v tolerance)) (between c1 c2)))
  (define (between c1 c2)
    (define t1 (contact-time c1))
    (define t2 (contact-time c2))
    (map (lambda (f) (point-at-time s1 (+ t1 (* f (- t2 t1))))) '(1/4 1/2 3/4)))
  (define (sort-contacts cs)
    (sort cs < #:key contact-time))
  (define (contact-at v endpoint?)
    (contact (nearest-time s1 v) v endpoint?))
  ; the endpoints of each segment that are on the other one
  (define (touching-endpoints)
    (append (for/list ([t '(0 1)]
                       [v (bezier-segment-endpoints s1)]
                       #:when (on-segment? s2 v tolerance))
              (contact t v #t))
            (for/list ([v (bezier-segment-endpoints s2)]
                       #:when (on-segment? s1 v tolerance))
              (contact-at v #t))))
  ; (listof Contact) -> (listof Vec)
  ; the ends of the parts that the segments share
  (define (shared-ends cs)
    (if (null? cs)
        null
        (append*
         (for/list ([c1 cs] [c2 (cdr cs)])
           (define v (contact-position c1))
           (if (and (ormap (lambda (other) (not (near? v other tolerance)))
                           (cons (contact-position c2) (between c1 c2)))
                    (together? c1 c2))
               (list v (contact-position c2))
               null)))))
  ; (listof Contact) -> (listof (listof Contact))
  ; where the segments are almost parallel the crossings found are many: group
  ; together the ones that belong to the same intersection
  (define (group-contacts cs)
    (reverse
     (map reverse
          (for/fold ([groups null]) ([c cs])
            (if (and (pair? groups) (together? (caar groups) c))
                (cons (cons c (car groups)) (cdr groups))
                (cons (list c) groups))))))
  ; (listof Contact) -> Vec
  (define (group-position cs)
    (define v (contact-position (first cs)))
    (cond [(findf contact-endpoint? cs) => contact-position]
          [(andmap (lambda (c) (near? v (contact-position c) tolerance)) cs) v]
          [else (point-at-time s1 (/ (+ (contact-time (first cs)) (contact-time (last cs))) 2))]))
  (cond [(not (segments-overlap-boxes? s1 s2 tolerance)) null]
        [else
         (define touching (sort-contacts (touching-endpoints)))
         (define shared (shared-ends touching))
         (remove-duplicates-positions
          (if (pair? shared)
              shared
              (map group-position
                   (group-contacts
                    (sort-contacts
                     (append touching
                             (map (lambda (v) (contact-at v #f))
                                  (segment-crossings s1 s2))))))))]))

; BezierSegment Vec -> Real
; New: produces the time of the point of the segment nearest to v, that is on the
; segment or very close to it
(define (nearest-time s v)
  ((if (line-segment? s) line-time-at-point curve-time-at-point) s v +inf.0))

; BezierSegment BezierSegment Real -> Boolean
; New: False if the segments are certainly farther than the tolerance
(define (segments-overlap-boxes? s1 s2 tolerance)
  (define margin (vec tolerance tolerance))
  (match-define (cons v0 v1) (points-bounding-box (bezier-segment->list s1)))
  (overlap-bounding-boxes? (cons (vec- v0 margin) (vec+ v1 margin))
                           (points-bounding-box (bezier-segment->list s2))))

; BezierSegment BezierSegment -> (listOf Vec)
; produce the points where two bezier segments cross; the same intersection can be
; found more than once.
; Changed: as before the segments are divided in halves until they are lines, but
; the same steps are used for every type of segment
(define (segment-crossings s1 s2)
  (define (halves s)
    (if (flat? s) (list s) (split-at-time s 0.5)))
  (if (not (segments-overlap-boxes? s1 s2 0))
      '()
      (match* ((halves s1) (halves s2))
        [((list _) (list _))
         (let ([i (segment-intersection (start-point s1) (end-point s1)
                                        (start-point s2) (end-point s2))])
           (if i
               (list i)
               ; two lines can miss each other by a rounding error when they
               ; meet at an endpoint
               (filter (lambda (v) (and (on-segment? s1 v (/ (precision) 10))
                                        (on-segment? s2 v (/ (precision) 10))))
                       (append (bezier-segment-endpoints s1)
                               (bezier-segment-endpoints s2)))))]
        [(parts1 parts2)
         (append* (for*/list ([a parts1] [b parts2])
                    (segment-crossings a b)))])))

; Path Path -> (listof Vec)
; New: produce the nodes of each path that are also on the other one. Where two
; paths share a part of their outline these are the points where it begins and ends
(define (shared-nodes p1 p2)
  (define (nodes-on a b)
    (filter (lambda (v)
              (ormap (lambda (s) (on-segment? s v (boolean-tolerance))) (path-segments b)))
            (path-nodes a)))
  (remove-duplicates-positions (append (nodes-on p1 p2) (nodes-on p2 p1))))

;;; Splitting at the intersections

; BezierSegment Vec -> (listof BezierSegment)
; split the segment at coordinates v.
; Changed: produces a list with one segment if v is not on the segment or is one
; of its endpoints, and an empty list if the whole segment is as small as a point.
; An endpoint very close to v is moved to v, so that the parts of different paths
; have exactly the same endpoints
(define (split-at-point s v)
  (define tolerance (* 2 (boolean-tolerance)))
  (define start? (near? (start-point s) v tolerance))
  (define end? (near? (end-point s) v tolerance))
  (cond [(and start? end? (<= (bezier-segment-length s) (* 2 tolerance))) null]
        [(or start? end?)
         (list (bezier-segment-with-endpoints s
                                              (if start? v (start-point s))
                                              (if end? v (end-point s))))]
        [(time-near-point s v tolerance)
         => (lambda (t)
              (match (split-at-time s t)
                [(list (? values s1) (? values s2))
                 (list (bezier-segment-with-endpoints s1 (start-point s) v)
                       (bezier-segment-with-endpoints s2 v (end-point s)))]
                [_ (list s)]))]
        [else (list s)]))

; (listof BezierSegment) (listof Vec) -> (listof BezierSegment)
(define (split-segments-with-points ss ints)
  (foldl (lambda (i acc)
           (append-map (lambda (s) (split-at-point s i)) acc))
         ss
         ints))

;;; Joining the parts

; (listof BezierSegment) (BezierSegment -> Boolean) -> (listof BezierSegment)
; rotate the segment list until the first segment satisfies the predicate
(define (cycle-segments-until los pred?)
  (define-values (before from) (splitf-at los (negate pred?)))
  (append from before))

; (listof BezierSegment) (listof BezierSegment) -> (listof Path)
; join the segments of two lists of segments (used for boolean operations).
; part is the outline that is being joined, from the last segment to the first.
; Changed: an outline is closed as soon as it comes back to any of its nodes, so
; outlines that touch in a point are separate paths
(define (join-segment-parts los1 los2)
  (define (--join los1 los2 part res)
    (define (follows? s)
      (or (null? part) (vec= (start-point s) (end-point (car part)))))
    (define l1 (cycle-segments-until los1 follows?))
    (define l2 (cycle-segments-until los2 follows?))
    (cond [(and (pair? l1) (follows? (car l1)))
           (--add (car l1) (cdr l1) los2 part res)]
          [(and (pair? l2) (follows? (car l2)))
           (--add (car l2) los1 (cdr l2) part res)]
          [(null? part) (reverse res)]
          [else (error 'join-segment-parts
                       "can't close the outline at ~a; does a path cross itself?"
                       (end-point (car part)))]))
  (define (--add s los1 los2 part res)
    (define-values (after from)
      (splitf-at (cons s part)
                 (lambda (other) (not (vec= (start-point other) (end-point s))))))
    (if (null? from)
        (--join los1 los2 after res)
        (--join los1 los2 (cdr from)
                (cons (path (reverse (append after (list (car from)))) #t) res))))
  (--join los1 los2 null null))

; Path -> Boolean
; New: True if the path is thinner than the tolerance
(define (sliver? p)
  (<= (abs (path-signed-area p)) (* (boolean-tolerance) (path-length p))))

;;; Operations

; Path Path (BezierSegment Path -> Boolean) (BezierSegment Path -> Boolean) -> (listof Path)
; New: the steps that were repeated in the three operations. bb1 is
; counter-clockwise. keep1? and keep2? choose the parts of each path to keep from
; their position in the other path.
; Where the paths share a part of the outline, it's an edge of the result only if
; both paths follow it in the same direction, and it's taken once, from bb1
(define (combine-paths bb1 bb2 keep1? keep2?)
  (define nodes (shared-nodes bb1 bb2))
  (define ss1 (split-segments-with-points (path-segments bb1) nodes))
  (define ss2 (split-segments-with-points (path-segments bb2) nodes))
  (define ints
    (remove-duplicates-positions (append nodes (bezier-intersections ss1 ss2))))
  (define s1 (split-segments-with-points ss1 ints))
  (define s2 (split-segments-with-points ss2 ints))
  (define kept1
    (filter (lambda (s)
              (define same (filter (curry same-segment? s) s2))
              (if (null? same)
                  (keep1? s bb2)
                  (ormap (curry same-direction? s) same)))
            s1))
  (define kept2
    (filter (lambda (s)
              (and (not (ormap (curry same-segment? s) s1))
                   (keep2? s bb1)))
            s2))
  (define all1? (= (length kept1) (length s1)))
  (define all2? (= (length kept2) (length s2)))
  ; a path that is kept whole is not changed
  (cond [(and all1? (null? kept2)) (list bb1)]
        [(and (null? kept1) all2?) (list bb2)]
        [(and all1? all2? (null? ints)) (list bb1 bb2)]
        [else (filter (negate sliver?) (join-segment-parts kept1 kept2))]))

; Symbol Path Path -> Void
; New: raises an error if the arguments are not closed paths
(define (check-closed-paths name p1 p2)
  (for ([p (list p1 p2)])
    (unless (and (path? p) (path-closed? p))
      (raise-argument-error name "closed path" p))))

; Path (listof Path) -> (listof Path)
; New: the operations work on a counter-clockwise first path. If p1 is clockwise
; every path of the result is reversed. (Before every path was given the same
; direction, so the holes were lost)
(define (restore-direction p1 ps)
  (if (clockwise? p1) (map path-reverse ps) ps))

; The three operations take two closed paths that don't cross themselves, made of
; any type of segment. The outer paths of the result have the direction of p1, the
; holes have the opposite direction. The list is empty if nothing is left.

; Path Path -> (listof Path)
; produce a list of paths subtracting the second path from the first
(define (bezier-subtract p1 p2)
  (check-closed-paths 'bezier-subtract p1 p2)
  (restore-direction p1 (combine-paths (c-clockwise p1)
                                       (clockwise p2)
                                       (negate midpoint-inside?)
                                       midpoint-inside?)))

; Path Path -> (listof Path)
; produce the union of two paths
(define (bezier-union p1 p2)
  (check-closed-paths 'bezier-union p1 p2)
  (restore-direction p1 (combine-paths (c-clockwise p1)
                                       (c-clockwise p2)
                                       (negate midpoint-inside?)
                                       (negate midpoint-inside?))))

; Path Path -> (listof Path)
; produce the intersection of two paths
(define (bezier-intersection p1 p2)
  (check-closed-paths 'bezier-intersection p1 p2)
  (restore-direction p1 (combine-paths (c-clockwise p1)
                                       (c-clockwise p2)
                                       midpoint-inside?
                                       midpoint-inside?)))

; Tests for the Boolean operations
(module+ test
  ; Real ... -> Path
  ; a closed polygon from the coordinates of its nodes
  (define (polygon . coordinates)
    (points->path (let loop ([cs coordinates])
                    (if (null? cs) null (cons (on (car cs) (cadr cs)) (loop (cddr cs)))))
                  #t))
  (define (rectangle x0 y0 x1 y1)
    (polygon x0 y0 x1 y0 x1 y1 x0 y1))
  (define (circle cx cy r)
    (define k (* r 0.5522847))
    (define (p on-curve? x y) (path-point (vec (+ cx x) (+ cy y)) on-curve?))
    (points->path (list (p #t r 0) (p #f r k) (p #f k r)
                        (p #t 0 r) (p #f (- k) r) (p #f (- r) k)
                        (p #t (- r) 0) (p #f (- r) (- k)) (p #f (- k) (- r))
                        (p #t 0 (- r)) (p #f k (- r)) (p #f r (- k)))
                  #t))
  (define square (rectangle 0 0 100 100))
  (define (areas ps) (sort (map path-signed-area ps) >))
  (define (total ps) (apply + (areas ps)))
  (define (inside? v ps)
    (odd? (count (lambda (p) (point-inside-path? v p)) ps)))

  ; checks the three operations against the definition, on a grid of points, and
  ; that the areas add up
  (define (check-operations a b)
    (define u (bezier-union a b))
    (define i (bezier-intersection a b))
    (define s (bezier-subtract a b))
    (check-true (andmap path-closed? (append u i s)))
    (define area-a (abs (path-signed-area a)))
    (define area-b (abs (path-signed-area b)))
    (check-= (+ (abs (total u)) (abs (total i))) (+ area-a area-b) 1)
    (check-= (abs (total s)) (- area-a (abs (total i))) 1)
    (define bb (combine-bounding-boxes (path-bounding-box a) (path-bounding-box b)))
    (for* ([n 12] [m 12])
      (define v (vec (+ (bounding-box-min-x bb) (* (bounding-box-width bb) (/ (+ n 0.437) 12)))
                     (+ (bounding-box-min-y bb) (* (bounding-box-height bb) (/ (+ m 0.619) 12)))))
      (define in-a (point-inside-path? v a))
      (define in-b (point-inside-path? v b))
      (check-equal? (inside? v u) (or in-a in-b) (format "union at ~a" v))
      (check-equal? (inside? v i) (and in-a in-b) (format "intersection at ~a" v))
      (check-equal? (inside? v s) (and in-a (not in-b)) (format "subtract at ~a" v))))

  (test-case "area and direction"
    (check-= (path-signed-area square) 10000 1e-6)
    (check-= (path-signed-area (circle 5 7 100)) (* pi 10000) 20)
    (check-true (clockwise? (path-reverse (circle 0 0 100))))
    (check-false (clockwise? (c-clockwise (path-reverse square)))))

  (test-case "point inside a path"
    (define diamond (polygon 0 -50 50 0 0 50 -50 0))
    ; the horizontal line passes through the nodes
    (check-true (point-inside-path? (vec 0 0) diamond))
    (check-false (point-inside-path? (vec 80 0) diamond))
    (check-false (point-inside-path? (vec 80 50) diamond))
    (check-false (point-inside-path? (vec 150 100) (circle 0 0 100))))

  (test-case "overlapping squares"
    (define other (rectangle 50 50 150 150))
    (check-equal? (bezier-union square other)
                  (list (polygon 0 0 100 0 100 50 150 50 150 150 50 150 50 100 0 100)))
    (check-equal? (bezier-subtract square other)
                  (list (polygon 0 0 100 0 100 50 50 50 50 100 0 100)))
    (check-equal? (bezier-intersection square other)
                  (list (polygon 100 50 100 100 50 100 50 50))))

  (test-case "more than one path"
    (define horizontal (rectangle 0 40 100 60))
    (define vertical (rectangle 40 0 60 100))
    (check-equal? (areas (bezier-subtract horizontal vertical)) '(800 800))
    ; the union of a C and a bar has a hole
    (define c (polygon 0 0 100 0 100 20 20 20 20 80 100 80 100 100 0 100))
    (check-equal? (areas (bezier-union c (rectangle 80 0 100 100))) '(10000 -3600))
    (check-equal? (areas (bezier-union (path-reverse c) (rectangle 80 0 100 100))) '(3600 -10000)))

  (test-case "one path inside the other or apart"
    (define small (rectangle 20 20 80 80))
    (define far (rectangle 200 200 300 300))
    (check-equal? (bezier-union square small) (list square))
    (check-equal? (bezier-intersection small square) (list small))
    (check-equal? (bezier-subtract small square) null)
    (check-equal? (bezier-subtract square small) (list square (path-reverse small)))
    (check-equal? (bezier-subtract (path-reverse square) small) (list (path-reverse square) small))
    (check-equal? (bezier-union square far) (list square far))
    (check-equal? (bezier-subtract square far) (list square))
    (check-equal? (bezier-intersection square far) null))

  (test-case "shared outlines"
    (for ([p (list square (circle 0 0 100) closed)])
      (for ([same (list p (path-reverse p))])
        (check-equal? (bezier-union p same) (bezier-union p p))
        (check-= (abs (total (bezier-union p same))) (abs (path-signed-area p)) 1e-6)
        (check-equal? (bezier-subtract p same) null)))
    (check-equal? (areas (bezier-union square (rectangle 100 20 200 80))) '(16000))
    (check-equal? (bezier-intersection square (rectangle 100 20 200 80)) null)
    (check-equal? (areas (bezier-subtract square (rectangle 0 20 80 80))) '(5200))
    ; only a corner in common
    (check-equal? (areas (bezier-union square (rectangle 100 100 200 200))) '(10000 10000)))

  (test-case "curves"
    (define round (circle 0 0 100))
    (define true-type
      (points->path (list (off 0 0) (off 100 0) (off 100 100) (off 0 100)) #t #:quadratic? #t))
    (for ([pair (list (list (circle 200 200 200) (circle 270 180 150))
                      (list round (path-reverse (circle 60 30 80)))
                      ; tangent outside, inside, and to a stem
                      (list round (circle 200 0 100))
                      (list round (circle 50 0 50))
                      (list round (rectangle -100 -150 -60 150))
                      (list (rectangle -100 -100 100 100) round)
                      ; almost the same outline
                      (list round (circle 0.3 0.1 100))
                      ; the three types of segment
                      (list closed (rectangle 50 50 250 120))
                      (list true-type closed)
                      (list true-type (circle 50 50 45)))])
      (check-operations (first pair) (second pair))
      (check-operations (second pair) (first pair))))

  (test-case "a node at the height of the other path"
    ; the paths are apart, but the coordinates of the circle are not integers
    (define round (circle 20 20 60))
    (define small (rectangle 110 10 130 30))
    (check-false (point-inside-path? (vec 130 20) round))
    (check-equal? (bezier-union round small) (list round small)))

  (test-case "intersections of two segments"
    (define arch (quadratic-segment (vec 0 0) (vec 50 100) (vec 100 0)))
    (define curve (cubic-segment (vec 0 0) (vec 0 100) (vec 100 100) (vec 100 0)))
    (define (horizontal y) (line-segment (vec 0 y) (vec 100 y)))
    (define (check-points s1 s2 expected)
      (for ([found (list (segment-intersections s1 s2) (segment-intersections s2 s1))])
        (check-equal? (length found) (length expected) (format "~a ~a: ~a" s1 s2 found))
        (for ([v expected])
          (check-true (ormap (lambda (other) (near? v other 0.01)) found)
                      (format "~a is not in ~a" v found)))))
    ; every point once, also where a curve is divided and where it is only touched
    (check-points arch (line-segment (vec 50 0) (vec 50 100)) (list (vec 50 50)))
    (check-points arch (horizontal 50) (list (vec 50 50)))
    (check-points arch (horizontal 32) (list (vec 20 32) (vec 80 32)))
    (check-points arch (horizontal 51) null)
    (check-points arch (quadratic-segment (vec 0 100) (vec 50 0) (vec 100 100)) (list (vec 50 50)))
    ; from the start to the end of the first segment
    (check-equal? (map vec-x (segment-intersections (line-segment (vec 100 32) (vec 0 32)) arch))
                  (sort (map vec-x (segment-intersections (horizontal 32) arch)) >))
    ; endpoints
    (check-points (horizontal 0) (line-segment (vec 100 0) (vec 200 0)) (list (vec 100 0)))
    (check-points (horizontal 0) (line-segment (vec 30 0) (vec 50 50)) (list (vec 30 0)))
    (check-points curve (horizontal 0) (list (vec 0 0) (vec 100 0)))
    ; shared parts
    (check-points curve curve (list (vec 0 0) (vec 100 0)))
    (check-points curve (bezier-segment-reverse curve) (list (vec 0 0) (vec 100 0)))
    (check-points (horizontal 0) (line-segment (vec 50 0) (vec 200 0)) (list (vec 50 0) (vec 100 0)))
    (check-points (first (split-at-time curve 0.6)) (second (split-at-time curve 0.3))
                  (list (point-at-time curve 0.3) (point-at-time curve 0.6)))
    ; a very sharp turn, that can't be divided into lines
    (check-points (line-segment (vec 119 64) (vec 190 152))
                  (cubic-segment (vec 149 13) (vec 114 137) (vec 175 84) (vec 117 37))
                  null))

  (test-case "intersections of two lists of segments"
    (define (points a b)
      (sort (map vec->list (bezier-intersections (path-segments a) (path-segments b)))
            (lambda (p q) (or (< (first p) (first q))
                              (and (= (first p) (first q)) (< (second p) (second q)))))))
    (check-equal? (points square (rectangle 50 50 150 150)) '((50 100) (100 50)))
    ; a corner belongs to two segments of each path
    (check-equal? (points square (rectangle 100 100 200 200)) '((100 100)))
    (check-equal? (points square square) '((0 0) (0 100) (100 0) (100 100)))
    (check-equal? (points square (rectangle 100 20 200 80)) '((100 20) (100 80)))
    (check-equal? (points (circle 0 0 100) (circle 200 0 100)) '((100 0)))
    (check-equal? (bezier-intersections null (path-segments square)) null))

  (test-case "only closed paths"
    (check-exn exn:fail:contract? (lambda () (bezier-union square open)))
    (check-exn exn:fail:contract? (lambda () (bezier-subtract open square)))
    (check-exn exn:fail:contract? (lambda () (bezier-intersection square null)))))

;;; ---------------------------------------------------------------------------
;;; AI-MODIFIED CODE: END
;;; ---------------------------------------------------------------------------





;;; ---------------------------------------------------------------------------
;;; Drawing
;;; AI-MODIFIED CODE: BEGIN
;;; Penti's original procedures to draw Bezier segments, moved here and extended
;;; by an AI (Claude) to draw paths too. The comments that begin with "Changed"
;;; and "New" say what is different.
;;; ---------------------------------------------------------------------------

; New
; BezierSegment, DrawingPath -> Void
; Adds the Bezier segment to the Drawing Path, from the current position of
; the Drawing Path (that has to be the first endpoint of the segment)
(define (add-bezier-segment b p)
  (match b
    [(line-segment _ p1)
     (send p line-to (vec-x p1) (vec-y p1))]
    [(struct quadratic-segment _)
     (add-bezier-segment (quadratic->cubic b) p)]
    [(cubic-segment _ p1 p2 p3)
     (send p curve-to
           (vec-x p1) (vec-y p1)
           (vec-x p2) (vec-y p2)
           (vec-x p3) (vec-y p3))]
    [_ (error "Object is not a valid Bézier")]))

; BezierSegment, DrawingPath -> Void
; Draws the Bezier segment in the Drawing Path
; Changed: it doesn't print the segment anymore
(define (bezier-segment->path b p)
  (define start (car (bezier-segment-endpoints b)))
  (send p move-to (vec-x start) (vec-y start))
  (add-bezier-segment b p))

; New
; Path, DrawingPath -> Void
; Draws the path in the Drawing Path as one continuous line, closed if the path
; is closed
(define (path->drawing-path pt p)
  (define start (car (path-nodes pt)))
  (send p move-to (vec-x start) (vec-y start))
  (for ([s (path-segments pt)])
    (add-bezier-segment s p))
  (when (path-closed? pt)
    (send p close)))

;
;; print-beziers
;; (listof Beziers) -> Void
;; print the beziers
;(define (print-beziers . bs)
;  (print (apply beziers->pict bs)))
;

; (or BezierSegment Path) ... -> Pict
; Produces a pict that represents the segments and the paths, scaled to fit.
; Segments and paths can be mixed
; Example
; (bezier-segments->pict (line-segment (vec 0 0) (vec 100 0))
;                        (path (list (line-segment (vec 0 0) (vec 50 80))) #f))
; Changed:
; - accepts paths
; - the pict can be placed inside other picts
; - the line has the same thickness whatever the size of the curves
; - without arguments (for example when an intersection is empty) or with curves
;   of no size it doesn't raise an error
(define (bezier-segments->pict . bs)
  (for ([b bs])
    (unless (or (bezier-segment? b) (path? b))
      (raise-argument-error 'bezier-segments->pict "(or/c bezier-segment? path?)" b)))
  (let* ([scene-side 300]
         [margin 25]
         [b-box (if (null? bs)
                    (point-bounding-box (vec 0 0))
                    (apply combine-bounding-boxes
                           (map (lambda (b)
                                  (if (path? b)
                                      (path-bounding-box b)
                                      (bezier-segment-bounding-box b)))
                                bs)))]
         [max-x (bounding-box-max-x b-box)]
         [max-y (bounding-box-max-y b-box)]
         [min-x (bounding-box-min-x b-box)]
         [min-y (bounding-box-min-y b-box)]
         [side (max (- max-x min-x) (- max-y min-y))]
         [f (if (= side 0) 1 (/ scene-side side))])
    (pict:dc
     (lambda (dc dx dy)
       (define old-brush (send dc get-brush))
       (define old-pen (send dc get-pen))
       (define old-transformation (send dc get-transformation))

       ; dx and dy are not in the units of the curves: move before scaling
       (send dc translate (+ dx margin) (+ dy margin))
       (send dc scale f (- f))
       (send dc translate (- min-x) (- max-y))
       (send dc set-brush "white" 'transparent)
       (send dc set-pen "Red" (/ 3 f) 'solid)

       (for ([b bs])
         (define p (new dc-path%))
         (if (path? b)
             (path->drawing-path b p)
             (bezier-segment->path b p))
         (send dc draw-path p 0 0 'winding))

       (send dc set-brush old-brush)
       (send dc set-pen old-pen)
       (send dc set-transformation old-transformation))
     (+ scene-side (* 2 margin)) (+ scene-side (* 2 margin)))))

(module+ test
  ; Pict -> Bytes
  ; The pixels of the pict
  (define (pict-pixels p)
    (define bitmap (pict:pict->bitmap p))
    (define-values (w h) (values (send bitmap get-width) (send bitmap get-height)))
    (define pixels (make-bytes (* 4 w h)))
    (send bitmap get-argb-pixels 0 0 w h pixels)
    pixels)

  (define blank-pixels (pict-pixels (pict:blank 350 350)))

  (define drawing-segments
    (list (line-segment (vec 0 0) (vec 200 0))
          (quadratic-segment (vec 200 0) (vec 300 150) (vec 200 300))
          (cubic-segment (vec 200 300) (vec 100 400) (vec 50 100) (vec 0 0))))

  (test-case "draw segments and paths"
    (define closed (path drawing-segments #t))
    (define pictures
      (list (apply bezier-segments->pict drawing-segments)
            (bezier-segments->pict closed)
            (bezier-segments->pict (path (take drawing-segments 2) #f))
            (bezier-segments->pict (car drawing-segments) closed)))
    (for ([p pictures])
      (check-true (pict:pict? p))
      (check-false (equal? (pict-pixels p) blank-pixels)))
    ; nothing is printed
    (check-equal? (let ([o (open-output-string)])
                    (parameterize ([current-output-port o])
                      (pict-pixels (car pictures)))
                    (get-output-string o))
                  ""))

  (test-case "an open path is not closed by the drawing"
    (define open (path (take drawing-segments 2) #f))
    (define (commands pt)
      (define p (new dc-path%))
      (path->drawing-path pt p)
      (define-values (closed-parts open-part) (send p get-datum))
      (list (length closed-parts) (pair? open-part)))
    (check-equal? (commands open) '(0 #t))
    (check-equal? (commands (path drawing-segments #t)) '(1 #f)))

  (test-case "the drawing doesn't depend on its position or on the size of the curves"
    (define closed (path drawing-segments #t))
    (define p (bezier-segments->pict closed))
    (check-equal? (pict-pixels (pict:inset/clip (pict:inset p 60 40 0 0) -60 -40 0 0))
                  (pict-pixels p))
    (check-equal? (pict-pixels (bezier-segments->pict (scale closed 8)))
                  (pict-pixels p)))

  (test-case "nothing to draw, curves without size, wrong arguments"
    (check-equal? (pict-pixels (bezier-segments->pict)) blank-pixels)
    (check-true (pict:pict? (bezier-segments->pict (line-segment (vec 5 5) (vec 5 5)))))
    (check-exn #rx"bezier-segment\\? path\\?"
               (lambda () (bezier-segments->pict (vec 0 0))))))

;;; ---------------------------------------------------------------------------
;;; AI-MODIFIED CODE: END
;;; ---------------------------------------------------------------------------
