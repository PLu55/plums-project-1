#lang racket/base

(provide (all-defined-out))

(require plums/math
         plums/timeline
         "rw-m.rkt"
         "bell.rkt")

(define (thong #:pitch (pitch (cent 0 220))
               #:dur1 (dur1 30.0)
               #:dur2 (dur2 0.0)
               #:dur3 (dur3 20.0)
               #:loud1 (loud1 (db -30))
               #:loud2 (loud2 (db -25))
               #:loud3 (loud3 (db -50))
               #:dist (dist 10.0)
               #:p-high (p-high 4)
               #:beta (beta 8.0))

          (bell1 #:dur1 dur1 
                 #:dur2 dur2 
                 #:loud loud1
                 #:loud_part loud2
                 #:pitch  pitch
                 #:dist dist)

          (rw-m2a #:loud loud3
                  #:dur dur3 
                  #:f0 pitch 
                  #:p-high p-high
                  #:beta beta              
                  #:density 2.0
                  #:dist dist))

(define (pjong #:dur1 (dur1 30.0)
               #:pitch (pitch (cent 0 220)))
  (tl-run
   (par
    (leaf* 20.0
          (bell1 #:dur1 30.0 
                 #:dur2 0.0 
                 #:loud (db -30)
                 #:loud_part (db -25)
                 #:pitch pitch
                 #:dist 10.0))
    (leaf* 20.0
          (rw-m2a #:loud (db -50) 
                  #:dur 20.0 
                  #:f0 pitch
                  #:p-high 4.0
                  #:beta 4.0         
                  #:density 2.0
                  #:dist 10.0)))))
