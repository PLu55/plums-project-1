#lang racket/base

(provide rm1
         rm2
         rm2a)

(require plums/base
         plums/math
         plums/sound-model
         plums/sound-model/repository/impulse
         plums/sound-model/repository/partials)

;; (define-namespace-anchor a)
;; (define ns (namespace-anchor->namespace a))
;; (current-namespace ns)

(def-sound-model (rm1 #:dur (dur 20.0)
                      #:loud (loud (db -45)) 
                      #:pitch (pitch 880.0)
                      #:gliss (gliss 0.0)
                      #:beta (beta 0.002)
                      #:slope (slope -5)
                      #:dslope (dslope -10)
                      #:n (n 25)
                      #:m (m 20)
                      #:Lx (Lx 1)
                      #:Ly (Ly 1)
                      #:dist (dist 0.0)
                      #:azm (azm 0.0)
                      #:elev (elev 0.0))
  (imp1 #:dur dur #:loud loud #:pitch pitch
        #:beta beta
        #:part (partial-sieve 
                (rectangular-membrane-partials #:np n #:nq n #:Lx Lx #:Ly Ly)
                pitch
                m)
        #:slope slope #:dslope dslope #:gliss gliss
        #:azm azm #:elev elev #:dist dist))

(def-sound-model (rm2 #:dur (dur 20.0) #:loud (loud (db -45)) 
                      #:pitch (pitch 880.0)
                      #:partials (partials
                                  (partial-sieve 
                                   (rectangular-membrane-partials #:np 40 #:nq 40
                                                                  #:Lx 1 #:Ly 1)
                                   pitch 20))
                      #:beta (beta 0.002)
                      #:gliss (gliss 0.0)
                      #:slope (slope -5) #:dslope (dslope -10)
                      #:dist (dist 0.0)
                      #:azm (azm 0.0))
  (imp1 #:dur dur #:loud loud #:pitch pitch
        #:beta beta
        #:part partials
        #:slope slope #:dslope dslope #:gliss gliss
        #:azm azm #:dist dist))

(def-sound-model (rm2a #:dur (dur 20)
              #:loud (loud (db -35))
              #:pitch (pitch 220)
              #:gliss (gliss 0.0)
              #:beta  (beta 0.002)
              #:ratio (ratio 1.0)
              #:range (range (cent 2400))
              #:slope (slope -1)
              #:dslope (dslope -3)
              #:nq (nq 60)
              #:n (n 40)
              #:azm (azm 0.0)
              #:dist (dist 10.0))
  (define fmin (* pitch ratio))
  (define fmax (* fmin range))
  (rm2 #:dur dur
       #:loud loud
       #:pitch pitch
       #:beta beta
       #:dist dist
       #:azm azm
       #:gliss gliss
       #:partials (filter-partials 
                   (rectangular-membrane-partials #:np nq #:nq nq  #:Lx 1 #:Ly 1)
                   pitch fmin fmax n) 
       #:slope slope 
       #:dslope dslope))

