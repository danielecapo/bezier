#lang racket/base

;;; AI-WRITTEN CODE (whole file)

; The module loaded by (require bezier): it provides the segments and paths,
; the vectors with the generic transformations, and the bounding boxes

(require "beziers.rkt"
         "vec.rkt"
         "bounding-box.rkt")

(provide (all-from-out "beziers.rkt"
                       "vec.rkt"
                       "bounding-box.rkt"))
