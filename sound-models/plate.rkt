#lang racket/base

(provide plate-1)

(require plums/math
         plums/sound-model
         plums/sound-model/repository/partials
         plums/sound-model/repository/impulse)

(define-namespace-anchor a)
(define ns (namespace-anchor->namespace a))
(current-namespace ns)

(def-sound-model (plate-1 #:dur (dur 30) 
                          #:loud (loud (db -30)) 
                          #:pitch (pitch 550.0)
                          #:gliss (gliss 0.0)
                          #:n (n 60)   ; partials in plate in each dimension
                          #:nx (nx #f) ; partials in plate in the x dimension
                          #:ny (ny #f) ; partials in plate in the y dimension
                          #:xy (xy 1)  ; ratio between the x and y dimension
                          #:m (m 20)   ; sieve, max number of parials per octave
                          #:beta (beta 0.001)
                          #:slope (slope -4)
                          #:dslope (dslope -4)
                          #:azm (azm 0.0)
                          #:dist (dist 10.0))
  (define np (if nx nx n))
  (define nq (if ny ny n))
  (define p1 (rectangular-membrane-partials #:np np #:nq nq #:Lx 1 #:Ly xy))
  (imp1 #:dur dur
        #:loud loud
        #:pitch pitch
        #:beta beta
        #:part (partial-sieve p1 pitch m)
        #:slope slope
        #:dslope dslope
        #:gliss gliss
        #:azm azm
        #:dist dist))
