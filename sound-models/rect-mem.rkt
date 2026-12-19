#lang racket

(provide (except-out (all-defined-out)))

(require plums/base
         plums/math
         ;plums/base/bpfun
         plums/timeline
         plums/sound-model
         plums/sound-model/repository/impulse
         plums/sound-model/repository/iteration
         plums/sound-model/repository/partials
         "bell.rkt"
         "rm.rkt"
         "remains.rkt")

; 784 beats better with 791
(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
;(define scale-1 '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0))
(define scale-2
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 791.0 820.0 919.0 1046.0 1109.0))

;;; Attack with sustained partials. Based on rm1 and remains1.
(def-sound-model (mx1 dur loud loud2 pitch n #:azm (azm 0.0))
                 (rm1 #:dur 30.0 #:loud loud #:pitch pitch #:slope -3 #:dslope -6 #:n n #:Lx 1 #:Ly 1 #:azm azm)
                 (remains1 #:dur 10.0 #:loud loud2 #:pitch (cent 0 pitch) #:azm azm))

;;; Randomly selection of rectangular membrane partials, equal
;;; distributed in octaves, position in polar coordinates.
(def-sound-model (rmi1 #:dur (dur 10.0) #:loud (loud (db -50)) #:pitch (pitch 55.0)
                       #:rf (rf 1.0) #:pdur (pdur 5.0) #:prange (prange 30) #:n (n 60)
                       #:Lx (Lx 1) #:Ly (Ly 1))
                 (iter12 #:dur dur
                         #:loud_t (const loud)
                         #:rf_t (const rf)
                         #:pitch_t (const pitch)
                         #:partials (partial-sieve
                                      (rectangular-membrane-partials #:np n #:nq n #:Lx Lx #:Ly Ly)
                                      pitch 20)
                         #:partial-range_t (const prange)
                         #:partial-dur_t (const pdur)
                         #:betar_t (const 0.3)
                         #:density_t (const 500.0)
                         #:slope -2
                         #:gliss_t (const 0.0)
                         #:azm_t (const 0.0)
                         #:dist_t (const 2.0)))

#; (define (reverb #:rt-low (rt-low 3.0)
                   #:rt-high (rt-high 2.0)
                   #:strip (strip 7)
                   #:plugin (plugin 1))
     (ardour-plugin-parameter rt-low 3 plugin strip)
     (ardour-plugin-parameter rt-high 4 plugin strip))

#|
(plums-init #:except '(open-stage-control) #:verbosity VERBOSITY-LOW)

;;;............................................................. New remains ...

(iter13 #:dur 10.0
        #:loud_t (const (db -30))
        #:pitch_t (const 440.0)
        #:partials  free-bar-partials
        #:partial-dur_t (const 0.05)
        #:density_t (const 10.0)
        #:slope -9
        #:x_t (bpfun/lin (0.0 -50)(10.0 50.0))
        #:y_t (const 2.0)
        #:doppler? #t)

(remains5 14 #:range 400 #:gliss 0.25 
          #:x_t (bpfun/lin (0.0 -30)(10.0 30)) 
          #:y_t (const 3.0))
 
(remains5 8 #:range 400 #:gliss 0.25 
          #:x_t (bpfun/lin (0.0 -30)(10.0 30)) 
          #:y_t (const 2.0))

(remains5 10 #:range 400 #:gliss 0.25 
          #:x_t (bpfun/lin (0.0 -50)(10.0 0)) 
          #:y_t (const 2.0)) 

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; rectangular-membrane
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(require plums/wb/wb-ardour)

(reverb #:rt-low 3.0 #:rt-high 2.0)
(reverb #:rt-low 6.0 #:rt-high 5.0)
(reverb #:rt-low 8.0 #:rt-high 6.0)

(pretty-print-columns 110)

(define (gen-rm1 #:dur (dur 40.0 ) 
                 #:loud (loud #f)
                 #:pitch (pitch 80.0)
                 #:dist (dist #f) 
                 #:slope (slope #f)
                 #:dslope (dslope #f)
                 #:n (n #f)
                 #:N (N 9))
  (for/list ((i (in-range 1 (add1 N))))
    `(rm1 #:dur ,dur #:pitch ,pitch
          ,@(if loud `(#:loud ,loud) '())
          ,@(if slope `(#:slope ,slope) '())
          ,@(if dslope `(#:dslope ,dslope) '())
          ,@(if dist `(#:dist ,dist) '())
          ,@(if n `(#:n ,n) '())
          #:Lx ,i #:Ly ,N)))

(for/list ((i (in-range 9)))(* 27.5 (expt 2 i)))
;(27.5 55.0 110.0 220.0 440.0 880.0 1760.0 3520.0 7040.0)

(for/list ((i (in-range 9)))(* (cent 220. 27.5) (expt 2 i)))
(for/list ((i (in-range 8)))(+ 22.5 (* i 45)))

(gen-rm1 #:dur 40 #:loud '(db -35) #:pitch 80.0 #:slope -3 #:dslope -3 #:n 200 #:dist 7.0 #:N 13)
(gen-rm1 #:dur 40 #:pitch 160.0 #:slope -4 #:dslope -5 #:n 100 #:dist 0.0 #:N 9)
(gen-rm1 #:dur 40 #:pitch 320.0 #:loud '(db -40) #:slope -4 #:dslope -6 
         #:n 100 #:dist 0.0 #:N 9)
(gen-rm1 #:dur 40 #:pitch 640.0 #:loud '(db -40) #:slope -5 #:dslope -6 
         #:n 50 #:dist 0.0 #:N 9)
(gen-rm1 #:dur 30 #:pitch 1280.0 #:loud '(db -40) #:slope -5 #:dslope -6 
#:n 50 #:dist 0.0 #:N 9)

;; Very loud!!!
(rm1 #:dur 60  #:loud (db -30) #:pitch 27.5 #:slope -3 #:dslope -3.5 
     #:n 200 #:Lx 9 #:Ly 9)
(rm1 #:dur 60 #:loud (db -38) #:pitch 27.5 #:slope -4 #:dslope -5 
     #:n 50 #:dist 10.0 #:Lx 9 #:Ly 9)

(rm1 #:dur 60 #:pitch 55. #:slope -3 #:dslope -4 #:n 200 #:Lx 1 #:Ly 9)
(rm1 #:dur 60 #:pitch 55. #:slope -3 #:dslope -4 #:n 200 #:Lx 9 #:Ly 9)
(rm1 #:dur 60 #:pitch 55. #:slope -3 #:dslope -4 #:n 200 #:Lx 1 #:Ly 1)

(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 1 #:Ly 9)
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 2 #:Ly 9)
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 3 #:Ly 9)
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 4 #:Ly 9)
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 5 #:Ly 9)
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 6 #:Ly 9)
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 7 #:Ly 9);;** 7:9!
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 8 #:Ly 9)
(rm1 #:dur 40 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 9 #:Ly 9)
(rm1 #:dur 60 #:pitch 80. #:slope -3 #:dslope -4 #:n 200 #:Lx 9 #:Ly 9)

(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 9)
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 2 #:Ly 9)
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 3 #:Ly 9)
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 4 #:Ly 9)
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 5 #:Ly 9)
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 6 #:Ly 9)
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 7 #:Ly 9) ;;**
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 8 #:Ly 9)
(rm1 #:dur 40 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 9 #:Ly 9)
(rm1 #:dur 60 #:pitch 110. #:slope -3 #:dslope -4 #:n 100 #:Lx 9 #:Ly 9)
(rm1 #:dur 60 #:pitch 110. #:slope -4 #:dslope -6 #:n 100 #:Lx 9 #:Ly 9)

(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 1 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 2 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 3 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 4 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 5 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 6 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 7 #:Ly 9) ;;** 7:9!
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 8 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -4 #:dslope -6 #:n 100 #:Lx 9 #:Ly 9)
(rm1 #:dur 40 #:pitch 160. #:slope -3 #:dslope -4 #:n 100 #:Lx 9 #:Ly 9)

(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6 
     #:n 100 #:Lx 1 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6 
     #:n 100 #:Lx 2 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6
     #:n 100 #:Lx 3 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6
     #:n 100 #:Lx 4 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6
     #:n 100 #:Lx 5 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6 
     #:n 100 #:Lx 6 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6 
     #:n 100 #:Lx 7 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6
     #:n 100 #:Lx 8 #:Ly 9)
(rm1 #:dur 30 #:pitch 320.0 #:loud (db -45) #:slope -4 #:dslope -6 
     #:n 100 #:Lx 9 #:Ly 9)

(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 1 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6
     #:n 100 #:Lx 2 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 3 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 4.5 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 5 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 5.9 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 6.97 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 8 #:Ly 9)
(rm1 #:dur 30 #:pitch 640.0 #:loud (db -45) #:slope -5 #:dslope -6 
     #:n 100 #:Lx 9 #:Ly 9)

(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -45) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 1 #:Ly 9)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 2 #:Ly 9)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 3 #:Ly 9)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 4 #:Ly 9)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 5 #:Ly 9)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 6 #:Ly 9)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 7.11 #:Ly 9.0)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 8 #:Ly 9)
(rm1 #:dur 30 #:pitch 1280.0 #:loud (db -40) #:slope -5 #:dslope -8 
     #:n 50 #:Lx 9 #:Ly 9)

(rm1 #:dur 60 #:pitch 80.0 #:loud (db -35) 
     #:slope -6 #:dslope -4 #:n 100 #:Lx 1 #:Ly 13
     #:dist 8.0)    

(rm1 #:dur 60 #:pitch 80.0 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 13
     #:dist 3.0)
   
(rm1 #:dur 60 #:pitch 80.0 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 13
     #:dist 1.0)

(rm1 #:dur 60 #:pitch 27.5 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 1
     #:dist 1.0)

(rm1 #:dur 60 #:pitch 27.5 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 1
     #:dist 2.5)

(rm1 #:dur 60 #:pitch 27.5 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 7 #:Ly 9
     #:dist 2.5)

(rm1 #:dur 60 #:pitch 27.5 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 1
     #:dist 5.0)

(rm1 #:dur 60 #:pitch 27.5 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 1
     #:dist 10.0) 

(rm1 #:dur 60 #:pitch 27.5 #:loud (db -35) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 1
     #:dist 20.0)

(rm1 #:dur 60 #:pitch 27.5 #:loud (db -53) 
     #:slope -3 #:dslope -4 #:n 100 #:Lx 1 #:Ly 1
     #:dist 40.0) 
 
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 1 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 2 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 3 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 4 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 5 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 6 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 7 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 8 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 9 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 10 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 11 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 12 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:slope -3 #:dslope -4 #:n 200 #:Lx 13 #:Ly 13)

(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0
     #:n 200 #:Lx 1 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0
     #:n 200 #:Lx 2 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 3 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 4 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 5 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 6 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 7 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 8 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 9 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 10 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 11 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 12 #:Ly 13)
(rm1 #:dur 40 #:pitch 80.0 #:loud (db -40) #:slope -3 #:dslope -3 #:dist 7.0 
     #:n 200 #:Lx 13 #:Ly 13)

(rm1 #:dur 1 #:pitch 80.0 #:loud (db -35) #:slope -6 #:dslope -1 #:dist 15.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 2 #:pitch 80.0 #:loud (db -35) #:slope -6 #:dslope -2 #:dist 15.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 4 #:pitch 80.0 #:loud (db -35) #:slope -6 #:dslope -2 #:dist 15.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 8 #:pitch 80.0 #:loud (db -35) #:slope -6 #:dslope -3 #:dist 15.0 
     #:n 100 #:Lx 13 #:Ly 13)

(rm1 #:dur 1 #:pitch 80.0 #:loud (db -35) #:slope -4 #:dslope -1 #:dist 5.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 2 #:pitch 80.0 #:loud (db -35) #:slope -4 #:dslope -2 #:dist 5.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 4 #:pitch 80.0 #:loud (db -35) #:slope -4 #:dslope -2 #:dist 5.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 8 #:pitch 80.0 #:loud (db -35) #:slope -4 #:dslope -3 #:dist 5.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 1 #:pitch 80.0 #:loud (db -35) #:slope -2 #:dslope -1 #:dist 0.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 2 #:pitch 80.0 #:loud (db -35) #:slope -2 #:dslope -2 #:dist 0.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 4 #:pitch 80.0 #:loud (db -35) #:slope -2 #:dslope -2 #:dist 0.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 8 #:pitch 80.0 #:loud (db -35) #:slope -2 #:dslope -3 #:dist 0.0 
     #:n 100 #:Lx 13 #:Ly 13)
(rm1 #:dur 10 #:pitch 80.0 #:loud (db -35) #:slope -6 #:dslope -3 #:dist 0.0 
     #:n 100 #:Lx 13 #:Ly 13)

(rm1 #:dur 2 #:pitch 160.0 #:loud (db -35) #:slope -6 #:dslope -4 #:dist 0.0 
     #:n 100 #:Lx 13 #:Ly 13)



(rm1 #:dur 40 #:pitch 140.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 5 #:Ly 9) ;+
(rm1 #:dur 40 #:pitch 140.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 7 #:Ly 9) ;+
(rm1 #:dur 40 #:pitch 140.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 9 #:Ly 9)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 9 #:Ly 10)
(rm1 #:dur 40 #:pitch 140.0 #:Lx 9 #:Ly 11)

(rm1 #:dur 20 #:pitch 220.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 5 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 7 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 20 #:pitch 220.0 #:Lx 9 #:Ly 9)

(rm1 #:dur 2 #:pitch 220.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 5 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 7 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 2 #:pitch 220.0 #:Lx 9 #:Ly 9)

(rm1 #:dur 20 #:pitch 440.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 5 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 7 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 9 #:Ly 9)

(rm1 #:dur 2 #:pitch 440.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 5 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 7 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 2 #:pitch 440.0 #:Lx 9 #:Ly 9)

(rm1 #:dur 20 #:pitch 880.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 5 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 7 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 9 #:Ly 9)

(rm1 #:dur 2 #:pitch 880.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 5 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 7 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 2 #:pitch 880.0 #:Lx 9 #:Ly 9)

(rm1 #:dur 20 #:pitch 1760.0 #:Lx 1 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 2 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 3 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 4 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 5 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 6 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 7 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 8 #:Ly 9)
(rm1 #:dur 20 #:pitch 1760.0 #:Lx 9 #:Ly 9)

(foo 20 880 0 11)
(foo 20 560 0 11)

(rm1 #:dur 20 #:pitch 560.0 #:Lx 1 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 2 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 3 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 4 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 5 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 6 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 7 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 8 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 9 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 10 #:Ly 11)
(rm1 #:dur 20 #:pitch 560.0 #:Lx 11 #:Ly 11)

(rm1 #:dur 20 #:pitch 440.0 #:Lx 1 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 2 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 3 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 4 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 5 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 6 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 7 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 8 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 9 #:Ly 11)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 10 #:Ly 11)
(rm1 #:dur 40 #:pitch 440.0 #:Lx 11 #:Ly 11)

(rm1 #:dur 20 #:pitch 880.0 #:Lx 1 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 2 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 3 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 4 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 5 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 6 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 7 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 8 #:Ly 11)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 9 #:Ly 11)
(rm1 #:dur 40 #:pitch 880.0 #:Lx 10 #:Ly 11)
(rm1 #:dur 40 #:pitch 880.0 #:Lx 11 #:Ly 11)

(foo 20 880 0 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 1 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 2 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 3 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 4 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 5 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 6 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 7 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 8 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 9 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 10 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 11 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 12 #:Ly 13)
(rm1 #:dur 20 #:pitch 880.0 #:Lx 13 #:Ly 13)

(rm1 #:dur 20 #:pitch 440.0 #:Lx 1 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 2 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 3 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 4 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 5 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 6 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 7 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 8 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 9 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 10 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 11 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 12 #:Ly 13)
(rm1 #:dur 20 #:pitch 440.0 #:Lx 13 #:Ly 13)

(rm1 #:dur 5 #:pitch 220.0 #:Lx 1 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 2 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 3 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 4 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 5 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 6 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 7 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 8 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 9 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 10 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 11 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 12 #:Ly 13)
(rm1 #:dur 5 #:pitch 220.0 #:Lx 13 #:Ly 13)


(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm 0.0 #:elev (* pi 1/4))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm (- (* pi 1/8)) #:elev (* pi 1/4))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm 0.0)
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm (- (* pi 1/8)))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm (- (* pi 1/4)))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm (- (* pi 1/2)))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm (/ pi 4))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm (- (/ pi 2)))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm (/ pi 2))
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm 0.0)
(rm1 #:dur 5 #:loud (db -30) #:pitch 220.0 #:Lx 13 #:Ly 13 #:azm pi)

(process
 (for ((phi (in-range 0.0 (* 2 pi 2) (* pi 1/8))))
   (rm1 #:dur 1 #:loud (db -30) #:pitch 220.0 #:n 50 #:Lx 13 #:Ly 13 #:azm phi)
   (delay 0.125)))

(for/time-c (t gt 60.0 #f)
            ((phi (in-range 0.0 (* 2 pi 2) (* pi 1/8))))
   (rm1 #:dur 1 #:loud (db -30) #:pitch 220.0 #:n 50 #:Lx 13 #:Ly 13 #:azm phi)
   (delay 0.125))

(process
 (for ((phi (in-range 0.0 (* 2 pi 10) (* pi 1/8))))
   (rm1 #:dur 2 #:loud (db -30) #:pitch 220.0 #:n 50 #:Lx 13 #:Ly 13 #:azm phi)
   (delay 0.06125)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (bind-rm1 #:dur (dur 40)
                  #:loud (loud (db -35)) 
                  #:pitch (pitch 70.0)
                  #:n (n 60)
                  #:scale (scale scale-1)
                  #:keys (keys keys-2)
                  #:slope (slope -4) 
                  #:dslope (dslope -4)
                  #:dist (dist 0.0))
  (for ((c scale)
        (key keys))
    (bind-key key
          (lambda (state) 
            (rm1 #:dur dur #:loud loud #:pitch (cent c pitch) 
                 #:slope slope #:dslope dslope #:dist dist
                 #:n n  #:Lx 1 #:Ly 1)))))

(bind-rm1 #:dur 20 #:pitch 140.0 #:n 100 #:dist 5)
(bind-rm1 #:dur 40 #:loud (db -35) #:pitch 70.0 #:n 100 #:dist 5 #:keys (drop keys-2 10))
(bind-rm1 #:dur 40 #:loud (db -40) #:pitch 280.0 #:n 100 #:dist 5 #:keys (drop keys-2 19))

(let ((dist 2))
  (bind-rm1 #:dur 40 #:pitch 160.0 #:n 100 #:dist dist)
  (bind-rm1 #:dur 30 #:loud (db -40) #:pitch 320.0 #:n 100 #:dist dist #:keys (drop keys-2 10))
  (bind-rm1 #:dur 40 #:loud (db -40) #:pitch 80.0 #:n 100 #:dist dist #:keys (drop keys-2 19)))



(bind-rm1 #:dur 4 #:pitch 640.0 #:n 40 #:dist 1)
(bind-rm1 #:dur 4 #:loud (db -40) #:pitch 320.0 #:n 100 #:dist 1 #:keys (drop keys-2 10))
(bind-rm1 #:dur 4 #:loud (db -40) #:pitch 160.0 #:n 100 #:dist 1 #:keys (drop keys-2 19))

(let ((dur 2)
      (slope -6)
      (dslope -12))
  (bind-rm1 #:dur dur #:pitch 640.0 #:n 40 #:slope slope #:dslope dslope #:dist 1)
  (bind-rm1 #:dur dur #:loud (db -40) #:pitch 320.0 #:n 100 #:slope -6 #:dslope -12 #:dist 1 #:keys (drop keys-2 10))
  (bind-rm1 #:dur dur #:loud (db -40) #:pitch 160.0 #:n 100 #:slope -4 #:dslope -9 #:dist 1 #:keys (drop keys-2 19)))

(let ((dur 2)
      (slope -6)
      (dslope -12))
  (bind-rm1 #:dur dur #:pitch 320.0 #:n 40 #:slope slope #:dslope dslope #:dist 1)
  (bind-rm1 #:dur dur #:loud (db -40) #:pitch 160.0 #:n 100 #:slope -6 #:dslope -12 #:dist 1 #:keys (drop keys-2 10))
  (bind-rm1 #:dur 3 #:loud (db -40) #:pitch 80.0 #:n 100 #:slope -4 #:dslope -9 #:dist 1 #:keys (drop keys-2 19)))


(define slope -3)
(define dslope -4)
(rm1 #:dur 40 #:loud (db -35)  #:slope slope #:dslope dslope
     #:pitch (cent 0.0 55.0) #:Lx 1 #:Ly 1)

(ratio->cent (/ 80 55))

(rm1 #:dur 60 #:loud (db -35) #:pitch (cent 0.0 27.5) 
     #:slope -3 #:dslope -6
     #:m 40 #:n 80 #:Lx 1 #:Ly 1)

(rm1 #:dur 60 #:loud (db -35) 
     #:pitch (cent 0.0 55.0) 
     #:slope -2.5 #:dslope -5
     #:m 40 #:n 80 #:Lx 1 #:Ly 1
     #:dist 2.0)

(rm1 #:dur 60 #:loud (db -45) #:pitch (cent 0.0 110.0) 
     #:slope -3 #:dslope -6
     #:m 30 #:n 24 #:Lx 1 #:Ly 1)


(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 0.0 55.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 220.0 55.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 407.0 55.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 584.0 55.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 791.0 55.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 919.0 55.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 1109.0 55.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 1109.0 55.0) #:Lx 7 #:Ly 9)

(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 0.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 220.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 407.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 584.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 791.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 919.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 1109.0 110.0) #:Lx 1 #:Ly 1)

(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 0.0 220.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 220.0 220.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 407.0 220.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 584.0 220.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 784.0 220.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 919.0 220.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 1109.0 220.0) #:Lx 1 #:Ly 1)

(ratio->cent (/ 80 55))

(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 649.0 55.0) #:Lx 1 #:Ly 1)

(rm1 #:dur 40 #:pitch (cent 0.0 80.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:pitch (cent 220.0 80.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:pitch (cent 407.0 80.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:pitch (cent 584.0 80.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:pitch (cent 784.0 80.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:pitch (cent 919.0 80.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 40 #:pitch (cent 1109.0 80.0) #:Lx 1 #:Ly 1)

(rm1 #:dur 40 #:loud (db -35) #:pitch (cent 0.0 110.0) #:Lx 1 #:Ly 1)

(rm1 #:dur 20 #:pitch (cent 0.0 160.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 220.0 160.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 407.0 160.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 584.0 160.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 784.0 160.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 919.0 160.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 1109.0 160.0) #:Lx 1 #:Ly 1)
 
(rm1 #:dur 20 #:pitch (cent 0.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 220.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 407.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 584.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 784.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 919.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 1109.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 1200.0 320.0) #:Lx 1 #:Ly 1)

(rm1 #:dur 20 #:pitch (cent 0.0 440.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 110.0 440.0) #:Lx 1 #:Ly 1) ;--
(rm1 #:dur 20 #:pitch (cent 220.0 440.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 361.0 440.0) #:Lx 1 #:Ly 1) ;-
(rm1 #:dur 20 #:pitch (cent 407.0 440.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 442.0 440.0) #:Lx 1 #:Ly 1) ;-
(rm1 #:dur 20 #:pitch (cent 584.0 440.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 784.0 440.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 820.0 440.0) #:Lx 1 #:Ly 1) ;-
(rm1 #:dur 20 #:pitch (cent 919.0 440.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 20 #:pitch (cent 1046.0 440.0) #:Lx 1 #:Ly 1) ;-
(rm1 #:dur 20 #:pitch (cent 1109.0 440.0) #:Lx 1 #:Ly 1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(require plums/sound-model/repository/impulse)
(reverb #:rt-low 6.0 #:rt-high 5.0)
(require plums/base/process)

(define p1 (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 13 #:Ly 7))
(define p1 (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1))


(define (bang loud pitch slope dist)
  (imp1 #:dur 40.0 #:loud loud #:pitch pitch
        #:beta 0.001
        #:part (partial-sieve 
                (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
                35.0 20)
        #:slope slope #:dslope -4 #:gliss 0.0
        #:azm 0.0 #:dist dist))

(define dur 2.5)
(define dur2 5.0)
(define pitch 35.0)


(let ((dur  2.5)(pitch 35.0)(dur2 5.0))
  (tl-run
   (seq
    (leaf dur (λ (t d)(bang (db -45) pitch -6 5.0)))
    (leaf dur (λ (t d)(bang (db -45) pitch -6 5.0)))
    (leaf dur (λ (t d)(bang (db -45) pitch -6 5.0)))
    (leaf dur (λ (t d)(bang (db -45) pitch -6 5.0)))
    (leaf dur (λ (t d)(bang (db -45) pitch -6 5.0)))
    (leaf dur (λ (t d)(bang (db -45) pitch -4 4.0)))

    (leaf dur (λ (t d)(bang (db -40) pitch -3 2.0)))
    (leaf dur (λ (t d)(bang (db -35) pitch -3 1.0)))
    (par 
     (leaf dur (λ (t d)(bang (db -15) pitch -1 4.0)))
     (leaf dur (λ (t d)(iter12 #:dur dur2
                       #:loud_t (const (db -40))
                       #:rf_t (const 1.0)
                       #:pitch_t (const pitch)
                       #:partials (partial-sieve p1 pitch 20)
                       #:partial-range_t (const 30.0)
                       #:partial-dur_t (const 3.4)
                       #:betar_t (const 0.3)
                       #:density_t (const 500.0)
                       #:slope -6
                       #:gliss_t (const 0.0)
                       #:azm_t (const 0.0)
                       #:dist_t (const 2.0)))
           )))))


(tl-run
  (seq
    (leaf dur (λ (t d) (bang (db -45) pitch -6 5.0)))
    (leaf dur (λ (t d) (bang (db -45) pitch -6 5.0)))))


(define (bang-bang (dur 2.5)
                    (dur2 20.0)
                    (pitch 55.0))
   (seq
    (leaf* dur (bang (db -45) pitch -6 5.0))
    (leaf* dur (bang (db -45) pitch -6 5.0))
    (leaf* dur (bang (db -45) pitch -6 5.0))
    (leaf* dur (bang (db -45) pitch -6 5.0))
    (leaf* dur (bang (db -45) pitch -6 5.0))
    (leaf* dur (bang (db -45) pitch -4 4.0))

    (leaf* dur (bang (db -40) pitch -3 2.0))
    (leaf* dur (bang (db -35) pitch -3 1.0))
    (par 
     (leaf* dur (bang (db -15) pitch -1 4.0))
     (leaf* dur (iter12 #:dur dur2
        #:loud_t (const (db -40))
        #:rf_t (const 1.0)
        #:pitch_t (const pitch)
        #:partials (partial-sieve p1 pitch 20)
        #:partial-range_t (const 30.0)
        #:partial-dur_t (const 3.4)
        #:betar_t (const 0.3)
        #:density_t (const 500.0)
        #:slope -6
        #:gliss_t (const 0.0)
        #:azm_t (const 0.0)
        #:dist_t (const 2.0))
    ))))

(tl-run
 (bang-bang 3.0 10.0 35.0))

(tl-run
 (bang-bang 2.5 10.0 55.0))

(let ((dur 2.5))
  (tl-run
   (par 
    (leaf* dur (bang (db -15) 35.0 -1 4.0))
    (leaf* dur (iter12 #:dur 20.0
                      #:loud_t (const (db -40))
                      #:rf_t (const 1.0)
                      #:pitch_t (const 35.)
                      #:partials (partial-sieve p1 35. 20)
                      #:partial-range_t (const 30.0)
                      #:partial-dur_t (const 3.4)
                      #:betar_t (const 0.3)
                      #:density_t (const 500.0)
                      #:slope -6
                      #:gliss_t (const 0)
                      #:azm_t (const 0.0)
                      #:dist_t (const 2))))))

(imp1 #:dur 40.0 #:loud (db -45) #:pitch 27.5
      #:beta 0.001
      #:part (partial-sieve 
              (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
              27.5 20)
      #:slope -5 #:dslope -4 #:gliss 0.0
      #:azm 0.0 #:dist 5.0)

(imp1 #:dur 50.0 #:loud (db -40) #:pitch 27.5
      #:beta 0.001
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
                27.5 20)
      #:slope -3 #:dslope -4 #:gliss 0.0
      #:azm 0.0 #:dist 2.0)

(imp1 #:dur 60.0 #:loud (db -35) #:pitch 27.5
      #:beta 0.001
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
                27.5 20)
      #:slope -1.5 #:dslope -4 #:gliss 0.0
      #:azm 0.0 #:dist 1.0)

(imp1 #:dur 40.0 #:loud (db -25) #:pitch 55.0
      #:beta 0.001
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
                55.0 20)
      #:slope -3 #:dslope -4 #:gliss 0.0
      #:azm 0.0 #:dist 1.0)

(imp1 #:dur 50.0 #:loud (db -35) #:pitch 40.0
      #:beta 0.001
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
                40.0 40)
      #:slope -1 #:dslope -4 #:gliss 0.0
      #:azm 0.0 #:dist 4.0)

(imp1 #:dur 40.0 #:loud (db -30) #:pitch 80.0
      #:beta 0.001
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
                80.0 20)
      #:slope -3 #:dslope -4 #:gliss 0.0
      #:azm 0.0 #:dist 10.0)

(imp1 #:dur 40.0 #:loud (db -30) #:pitch 80.0
      #:beta 0.001
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 1 #:Ly 1)
                80.0 20)
      #:slope -6 #:dslope -6 #:gliss 0.0
      #:azm 0.0 #:dist 1.0)

(imp1 #:dur 40.0 #:loud (db -30) #:pitch 80.0
      #:beta 0.001
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 196 #:nq 196 #:Lx 13 #:Ly 7)
                80.0 20)
      #:slope -6 #:dslope -6 #:gliss 0.0
      #:azm 0.0 #:dist 1.0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(tl-run
 (seq
  (leaf* 25
        (bell1 #:dur1 40 
               #:dur2 25 
               #:loud (db -25)
               #:loud_part (db -15)
               #:pitch  (cent 0 80.0)
               #:dist 2.0))
  (leaf* 25
        (bell1 #:dur1 40 
               #:dur2 60 
               #:loud (db -25)
               #:loud_part (db -15)
               #:pitch  (cent 220 80.0)
               #:dist 2.0))
  (leaf* 2
        (bell1 #:dur1 30 
               #:dur2 20 
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 0 160.0)
               #:dist 3.0))
  (leaf* 2
        (bell1 #:dur1 30 
               #:dur2 20 
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 220 160.0)
               #:dist 7.0))
  (leaf* 2
        (bell1 #:dur1 30 
               #:dur2 20 
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 784 160.0)
               #:dist 10.0))))

(bell1 #:dur1 40.0 
       #:dur2 0.0
       #:loud (db -25)
       #:loud_part (db -15)
       #:pitch  (cent 0 27.5)
       #:dist 2.0)

(bell1 #:dur1 40.0
       #:dur2 0.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 55)
       #:dist 2.0)

(bell1 #:dur1 40.0
       #:dur2 0.0
       #:loud (db -40)
       #:loud_part (db -15)
       #:pitch  (cent 791 55.0)
       #:dist 2.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -40)
       #:loud_part (db -15)
       #:pitch  (cent 0 110.0)
       #:dist 2.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 40.0)
       #:dist 2.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 80.0)
       #:dist 2.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 220 80.0)
       #:dist 2.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 784 80.0)
       #:dist 2.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 220 80.0)
       #:dist 2.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 160.0)
       #:dist 10.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -25)
       #:pitch  (cent 220 160.0)
       #:dist 10.0)

(bell1 #:dur1 30.0
       #:dur2 40.0
       #:loud (db -30)
       #:loud_part (db -30)
       #:pitch  (cent 784 160.0)
       #:dist 10.0)

(bell1 #:dur1 30.0
       #:dur2 40.0
       #:loud (db -30)
       #:loud_part (db -30)
       #:pitch  (cent 0 320.0)
       #:dist 10.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 220 320.0)
       #:dist 10.0)

(bell1 #:dur1 30 
       #:dur2 20 
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 784 320.0)
       #:dist 10.0)

(bell1 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -40)
       #:loud_part (db -15)
       #:pitch  (cent 0 640.0)
       #:dist 10.0)

(for/list ((i (in-range 9)))
  (* (cent 220 27.5) (expt 2 i)))
'(80 160 320 640 1280 2560 5120 10240)

'(55 110 220 440 880 1760 3520 7040)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



(let ((brk #f))
  (bind-key #\o
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! brk #f)
                    (bell2 #:dur1 30 
                           #:dur2 +inf.0
                           #:break (lambda () brk)
                           #:loud (db -20)
                           #:loud_part (db -15)
                           #:pitch  (cent 0 80.0)
                           #:dist 5.0))
                  (set! brk #t)))))

(let ((brk #f))
  (bind-key #\i
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! brk #f)
                    (bell2 #:dur1 30 
                           #:dur2 +inf.0
                           #:break (lambda () brk)
                           #:loud (db -20)
                           #:loud_part (db -15)
                           #:pitch  (cent 220 80.0)
                           #:dist 5.0))
                  (set! brk #t)))))

(bell2 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -20)
       #:loud_part (db -15)
       #:pitch  (cent 0 27.5)
       #:dist 2.0)

(bell2 #:dur1 40.0
       #:dur2 20.0
       #:loud (db -20)
       #:loud_part (db -18)
       #:slope -3
       #:dslope -5
       #:slope_part -12
       #:pitch  (cent 0 55)
       #:dist 2.0)

(bell2 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 220 55)
       #:dist 2.0)

(bell2 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 80.0)
       #:dist 20.0)

(bell2 #:dur1 30.0
       #:dur2 20.0
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 55.0)
       #:dist 2.0)

(bell2 #:dur1 30.0
       #:dur2 20.
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 110.0)
       #:dist 2.0)

(bell2 #:dur1 30.0 
       #:dur2 20.0 
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 220 110.0)
       #:dist 2.0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define p1 (rectangular-membrane-partials #:np 200 #:nq 200 #:Lx 1 #:Ly 1))

(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 27.5) #:n 200 #:prange 100)
(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 220 27.5) #:n 200 #:prange 100)
(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 784 27.5) #:n 200 #:prange 100)
(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 55.0) #:n 200 #:prange 100)
(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 220 55.0) #:n 200 #:prange 100)
(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 784 55.0) #:n 200 #:prange 100)
(remains1 #:dur 10.0 #:loud (db -60) #:pitch (cent 784 55.0) #:n 60 #:slope -12 #:prange 50) 
(remains1 #:dur 10.0 #:loud (db -50) #:pitch (cent 784 55.0) #:n 60 #:slope -9 #:prange 100)
(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 784 55.0) #:n 60 #:slope -9 #:prange 100) 
(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 784 55.0) #:n 50 #:slope -6)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 110.0) #:n 40 #:slope -6)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 784 110.0) #:prange 40)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 220.0) #:prange 30)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 784 220.0) #:prange 20)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 440.0) #:prange 20)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 784 440.0) #:prange 20)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 880.0) #:prange 20)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 784 880.0) #:prange 20) 

(remains1 #:dur 60.0 #:loud (db -45) #:dist 10.0 #:azm pi
          #:pitch (cent 0 27.5) #:n 200 #:prange 15)

;;; 3 stämmor?
(define fref 27.5)
(define fref 55.0)
(define fref (cent 220 27.5))
(define fref (cent 0 110.0))
(define fref (cent 0 220.0))

(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 1.0
          #:n 60 #:slope -12 #:prange 1 #:fade-in 0.2)
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 2.0
          #:n 60 #:slope -12 #:prange 1 #:fade-in 0.2)
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 3.0
          #:n 60 #:slope -12 #:prange 1 #:fade-in 0.2)

(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 1.0
          #:n 60 #:slope -12 #:prange 2 #:fade-in 0.2)
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 1.0
          #:n 60 #:slope -12 #:prange 3 #:fade-in 0.2)


(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 1.0
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2)
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 1.26
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 1.6
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2)
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 2.0
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 2.52
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 3.2
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 fref) #:rf 4.0
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 fref) #:rf 5.04
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2)
(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 fref) #:rf 6.4
          #:n 60 #:slope -12 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 8.0
          #:n 100 #:slope -6 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 10.08
          #:n 100 #:slope -6 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 12.8
          #:n 100 #:slope -6 #:prange 4 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 16.0
          #:n 100 #:slope -6 #:prange 6 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 20.16
          #:n 100 #:slope -6 #:prange 6 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 25.6
          #:n 100 #:slope -6 #:prange 6 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 32.0
          #:n 100 #:slope -6 #:prange 6 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 40.32
          #:n 200 #:slope -6 #:prange 6 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 51.12
          #:n 200 #:slope -6 #:prange 6 #:fade-in 0.2) 
(remains1 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 fref) #:rf 64.0
          #:n 200 #:slope -6 #:prange 6 #:fade-in 0.2) 

;;; intro
;;; Kanske skall göra en diskret version?
(remains6 #:dur 40.0 #:loud (db -50) #:pitch (cent 0 fref)
          #:rf_t (const 1.0)
          #:prange_t (bpfun/exp (4.0 1.0)(35.0 16.))
          #:pdur_t (const 5.0)
          #:n 60 #:slope -4 #:fade-in 0.2 #:dist_t (const 20.0))


(remains4 #:dur 15.0 #:loud (db -25) #:pitch (cent 0 110.0) #:rf 8.0
          #:pdur_t (bpfun/exp (0.0 3.0)(12.0 0.02))
          #:density_t (bpfun/exp (5.0 300.0)(12.0 1.))
          #:n 100 #:slope -6 #:prange 4 #:fade-in 0.2) 




(remains1 #:dur 10.0 #:loud (db -45) #:pitch (cent 0 110.0) #:xy 1
          #:n 200 #:prange 100)

(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 220.0) #:xy 1 #:rf 6
          #:n 200 #:prange 100)

(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 220.0) #:xy 1 #:rf 8
          #:n 200 #:prange 100)

(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 220.0) #:xy 9/7
          #:n 200 #:prange 100)

(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 220.0) #:xy 5/9
          #:n 200 #:prange 30)

(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 220.0) #:xy 7/9
          #:n 200 #:prange 100)

(remains1 #:dur 10.0 #:loud (db -35) #:pitch (cent 0 220.0) #:xy 8/9
          #:slope -6 #:n 200 #:prange 30)

9/7
(cent 400 1.0)

(let ((f0 70.0)
      (f1 70.0)
      (range 2.0)
      (n 20))
  (for ((i (in-range n)))
    (printf "(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 ~a) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      ~a ~a ~a 40))~n~n" f0 f0 (* (expt range i) f1)(* (expt range (add1 i)) f1))))

(remains2 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 27.5) #:slope -6
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      27.5 55.0 110. 40))

(remains2 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 27.5) #:slope -6
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      27.5 110.0 220. 40))

(remains2 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 27.5) #:slope -6
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      27.5 110.0 220. 40))


(remains2 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 70.0) #:slope -6
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 70.0 220. 40))

(remains2 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 70.0) #:slope -6
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 140.0 440. 40))

(remains2 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 70.0) #:slope -6
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 440.0 880. 40))

(remains2 #:dur 10.0 #:loud (db -40) #:pitch (cent 0 70.0) #:slope -6
           #:partials (filter-partials
                       (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                       70.0 880.0 1720. 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 70.0 87.5 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 87.5 109.375 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 109.375 136.71875 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 136.71875 170.8984375 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 170.8984375 213.623046875 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 213.623046875 267.02880859375 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 267.02880859375 333.7860107421875 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 333.7860107421875 417.2325134277344 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 417.2325134277344 521.540641784668 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 521.540641784668 651.925802230835 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 651.925802230835 814.9072527885437 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 814.9072527885437 1018.6340659856796 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 1018.6340659856796 1273.2925824820995 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 1273.2925824820995 1591.6157281026244 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 1591.6157281026244 1989.5196601282805 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 1989.5196601282805 2486.8995751603507 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 2486.8995751603507 3108.6244689504383 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 3108.6244689504383 3885.780586188048 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                      70.0 3885.780586188048 4857.22573273506 40))

(remains2 #:dur 10.0 #:loud (db -30) #:pitch (cent 0 70.0) #:slope -9
           #:partials (filter-partials
                      (rectangular-membrane-partials #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                      70.0 4857.22573273506 6071.532165918825 40))


;;;;;;;;;;;;;;;;;;;;;;;

(bell2 #:dur1 30.0
       #:dur2 60.0
       #:loud (db -25)
       #:loud_part (db -15)
       #:pitch  (cent 0 80.0)
       #:dist 20.0)

(bell2 #:dur1 30.0
       #:dur2 60.0
       #:loud (db -25)
       #:loud_part (db -15)
       #:pitch  (cent 0 80.0)
       #:dist 10.0)

(let ((f0 27.5))
  (remains2 #:dur 10.0.0 #:loud (db -40) #:pitch (cent 0 f0) #:dist 10.0
            #:partials (filter-partials
                        (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                        f0 f0 (* f0 (expt 2 2)) 40)))
(let ((f0 27.5))
  (remains2 #:dur 10.0.0 #:loud (db -40) #:pitch (cent 0 f0) #:dist 10.0
            #:partials (filter-partials
                        (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                        f0 (* f0 (expt 2 1))(* f0 (expt 2 2)) 40)))

(let ((f0 80))
  (remains2 #:dur 10.0.0 #:loud (db -35) #:pitch (cent 0 f0) #:dist 10.0
            #:partials (filter-partials
                        (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                        f0 (* f0 (expt 2 2))(* f0 (expt 2 3)) 40)))

(let ((f0 80))
  (remains2 #:dur 10.0.0 #:loud (db -35) #:pitch (cent 0 f0) #:dist 10.0
            #:partials (filter-partials
                        (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                        f0 (* f0 (expt 2 3))(* f0 (expt 2 4)) 40)))

(let ((f0 80))
  (remains2 #:dur 10.0.0 #:loud (db -35) #:pitch (cent 0 f0) #:dist 10.0
            #:partials (filter-partials
                        (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                        f0 (* f0 (expt 2 4))(* f0 (expt 2 5)) 40)))

(let ((f0 80))
  (remains2 #:dur 10.0.0 #:loud (db -40) #:pitch (cent 0 f0) #:dist 10.0
            #:partials (filter-partials
                        (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                        f0 (* f0 (expt 2 5))(* f0 (expt 2 6)) 40)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; bands
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



(define (intervals f0 step range n)
  (for/list ((i (in-range n)))
    (list i (cent (* step i) f0) (cent (+ (* step i) range) f0))))

(intervals 27.5 200 400 51) 
(intervals 80.0 400 400 21) 
(intervals 70.0 600 600 14) 
(intervals 27.5 400 1200 20) 

(remains3 3 #:range 400)
(remains3 3 #:range 600)

(remains3 0 #:range 3600)

(remains3 0 #:range 2400)
(remains3 2 #:range 1200)
(remains3 3 #:range 1200)
(remains3 4 #:range 1200)
(remains3 5 #:range 1200)
(remains3 6 #:range 1200)
(remains3 7 #:range 1200)
(remains3 7 #:range 1200)
(remains3 8 #:range 1200)
(remains3 9 #:range 1200)
(remains3 10 #:range 1200)
(remains3 11 #:range 1200)
(remains3 12 #:range 1200)
(remains3 13 #:range 1200)
(remains3 14 #:range 1200)
(remains3 15 #:n 400 #:range 1200)
(remains3 16 #:n 400 #:range 1200)

;*** körlika
(remains3 0 #:range 2400)
(remains3 2 #:range 1200 #:gliss 1.5)
(remains3 3 #:range 1200 #:gliss 0.25)
(remains3 4 #:range 1200 #:gliss 0.25)
(remains3 5 #:range 1200 #:gliss 0.25) 
(remains3 6 #:range 1200 #:gliss 0.25)
(remains3 7 #:range 1200 #:gliss 1.5)
(remains3 7 #:range 1200 #:gliss -1.5)
(remains3 7 #:range 1200 #:gliss -2.5)
(remains3 7 #:range 1200 #:gliss -0.25)
(remains3 8 #:range 1200 #:gliss -0.25)
(remains3 8 #:range 1200 #:gliss 0.25)
(remains3 9 #:range 1200 #:gliss 0.25 #:azm (/ pi 2.))
(remains3 10 #:range 1200 #:gliss 0.25)
(remains3 11 #:range 1200 #:gliss 0.25 #:azm (/ pi -2.))
(remains3 12 #:range 1200 #:gliss 0.25)
(remains3 13 #:range 1200 #:gliss 0.25)
(remains3 14 #:range 1200 #:gliss 0.25)
(remains3 15 #:n 400 #:range 1200 #:gliss 0.25)
(remains3 16 #:n 400 #:range 1200 #:gliss 0.25)

(remains3 0 #:range 2400)
(remains3 2 #:range 400)
(remains3 3 #:range 400)
(remains3 4 #:range 400)
(remains3 5 #:range 400)
(remains3 6 #:range 400)
(remains3 7 #:range 400)
(remains3 8 #:range 400)
(remains3 9 #:range 400)
(remains3 10 #:range 400)
(remains3 11 #:range 400)
(remains3 12 #:range 400)
(remains3 13 #:range 400)
(remains3 14 #:range 400)
(remains3 15 #:n 400 #:range 400)
(remains3 16 #:n 400 #:range 400)
(remains3 20 #:n 400 #:range 400)

(remains3 0 #:range 2400)
(remains3 2 #:range 400 #:gliss 0.25)
(remains3 3 #:range 400 #:gliss 0.25)
(remains3 4 #:range 400 #:gliss 0.25)
(remains3 5 #:range 400 #:gliss 0.25)
(remains3 6 #:range 400 #:gliss 0.25)
(remains3 7 #:range 400 #:gliss 0.25)
(remains3 8 #:range 400 #:gliss 0.25)
(remains3 9 #:range 400 #:gliss 0.25)
(remains3 10 #:range 400 #:gliss 0.25)
(remains3 11 #:range 400 #:gliss 0.25)
(remains3 12 #:range 400 #:gliss 0.25)
(remains3 13 #:range 400 #:gliss 0.25)
(remains3 14 #:range 400 #:gliss 0.25)
(remains3 15 #:n 400 #:range 400 #:gliss 0.25)
(remains3 16 #:n 400 #:range 400 #:gliss 0.25)
(remains3 20 #:n 400 #:range 400 #:gliss 0.25)

;;; maybe doppler shift and and movement of the above?

(define (foo n step range)
  (for ((i (in-range n)))
    (printf "(remains3 ~a #:step ~a #:range ~a)~n" i step range)))

(foo 40 200 400)

(remains3 0 #:step 200 #:range 400)
(remains3 1 #:step 200 #:range 400) ;--- No partials
(remains3 2 #:step 200 #:range 400)
(remains3 3 #:step 200 #:range 400)
(remains3 4 #:step 200 #:range 400) ;--- No paprtials
(remains3 5 #:step 200 #:range 400)
(remains3 6 #:step 200 #:range 400)
(remains3 7 #:step 200 #:range 400)
(remains3 8 #:step 200 #:range 400)
(remains3 9 #:step 200 #:range 400)
(remains3 10 #:step 200 #:range 400)
(remains3 11 #:step 200 #:range 400)
(remains3 12 #:step 200 #:range 400)
(remains3 13 #:step 200 #:range 400)
(remains3 14 #:step 200 #:range 400)
(remains3 15 #:step 200 #:range 400)
(remains3 16 #:step 200 #:range 400)
(remains3 17 #:step 200 #:range 400)
(remains3 18 #:step 200 #:range 400)
(remains3 19 #:step 200 #:range 400)
(remains3 20 #:step 200 #:range 400)
(remains3 21 #:step 200 #:range 400)
(remains3 22 #:step 200 #:range 400)
(remains3 23 #:step 200 #:range 400)
(remains3 24 #:step 200 #:range 400)
(remains3 25 #:step 200 #:range 400)
(remains3 26 #:step 200 #:range 400)
(remains3 27 #:step 200 #:range 400)
(remains3 28 #:step 200 #:range 400)
(remains3 29 #:step 200 #:range 400)
(remains3 30 #:step 200 #:range 400)
(remains3 31 #:step 200 #:range 400)
(remains3 32 #:step 200 #:range 400)
(remains3 33 #:step 200 #:range 400)
(remains3 34 #:step 200 #:range 400)
(remains3 35 #:step 200 #:range 400)
(remains3 36 #:n 400 #:step 200 #:range 400)
(remains3 37 #:n 400 #:step 200 #:range 400)
(remains3 38 #:n 400 #:step 200 #:range 400)
(remains3 39 #:n 400 #:step 200 #:range 400)

(remains3 29 #:step 200 #:range 400 #:gliss 0.25)
(remains3 30 #:step 200 #:range 400 #:gliss 0.25)
(remains3 31 #:step 200 #:range 400 #:gliss 0.25)
(remains3 32 #:step 200 #:range 400 #:gliss 0.25)
(remains3 33 #:step 200 #:range 400 #:gliss 0.25)
(remains3 34 #:step 200 #:range 400 #:gliss 0.25)
(remains3 35 #:step 200 #:range 400 #:gliss 0.25)


'((0 70.0 140.0)
  (1 88.2 176.4)
  (2 111.1 222.2)
  (3 140.0 280.0)
  (4 176.4 352.8)
  (5 222.2 444.5)
  (6 280.0 560.0)
  (7 352.8 705.6)
  (8 444.5 888.9)
  (9 560.0 1120.0)
  (10 705.5 1411.1)
  (11 888.9 1777.9)
  (12 1120.0 2240.0)
  (13 1411.1 2822.2)
  (14 1777.9 3555.8)
  (15 2240.0 4480.0)
  (16 2822.2 5644.4)
  (17 3555.8 7111.6)
  (18 4480.0 8960.0)
  (19 5644.4 11288.9))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(mx1 20.0 (db -40)(db -55) (cent 0.0 27.0) 50)
(mx1 20 (db -40)(db -55) (cent 0.0 55.0) 30)
(mx1 20 (db -40)(db -55) (cent 0.0 110.0) 30)
(mx1 20 (db -40)(db -55) (cent 220.0 110.0) 30)
(mx1 20 (db -40)(db -60) (cent 784.0 110.0) 30)
(mx1 20 (db -40)(db -60) (cent 0.0 220.0) 20)
(mx1 20 (db -40)(db -60) (cent 220.0 220.0) 20)
(mx1 20 (db -40)(db -60) (cent 584.0 220.0) 20)
(mx1 20 (db -40)(db -60) (cent 784.0 220.0) 20)

(mx1 40 (db -45)(db -60) (cent 0.0 110.0) 20)
(mx1 20 (db -45)(db -60) (cent 220.0 110.0) 20 #:azm (/ pi 4)) ;*****
(mx1 20 (db -45)(db -60) (cent 407.0 110.0) 20) ;***
(mx1 20 (db -45)(db -60) (cent 584.0 110.0) 20) ;****
(mx1 20 (db -45)(db -60) (cent 784.0 110.0) 20)  ;*****
(mx1 20 (db -45)(db -60) (cent 919.0 110.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1109.0 110.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1200.0 110.0) 20) 

(mx1 20 (db -45)(db -60) (cent 0.0 220.0) 20)
(mx1 20 (db -45)(db -60) (cent 220.0 220.0) 20) ;*****
(mx1 20 (db -45)(db -60) (cent 407.0 220.0) 20) ;***
(mx1 20 (db -45)(db -60) (cent 584.0 220.0) 20) ;****
(mx1 20 (db -45)(db -60) (cent 784.0 220.0) 20)  ;*****
(mx1 20 (db -45)(db -60) (cent 919.0 220.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1109.0 220.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1200.0 220.0) 20) 

(mx1 20 (db -45)(db -60) (cent 0.0 440.0) 20)
(mx1 20 (db -45)(db -60) (cent 220.0 440.0) 20) ;*****
(mx1 20 (db -45)(db -60) (cent 407.0 440.0) 20) ;***
(mx1 20 (db -45)(db -60) (cent 584.0 440.0) 20) ;****
(mx1 20 (db -45)(db -60) (cent 784.0 440.0) 20)  ;*****
(mx1 20 (db -45)(db -60) (cent 919.0 440.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1109.0 440.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1200.0 440.0) 20) 

(mx1 20 (db -45)(db -60) (cent 0.0 220.0) 20)
(mx1 20 (db -45)(db -60) (cent 110.0 220.0) 20)
(mx1 20 (db -45)(db -60) (cent 220.0 220.0) 20) ;*****
(mx1 20 (db -45)(db -60) (cent 361.0 220.0) 20)
(mx1 20 (db -45)(db -60) (cent 407.0 220.0) 20) ;***
(mx1 20 (db -45)(db -60) (cent 442.0 220.0) 20)
(mx1 20 (db -45)(db -60) (cent 584.0 220.0) 20) ;****
(mx1 20 (db -45)(db -60) (cent 784.0 220.0) 20)  ;*****
(mx1 20 (db -45)(db -60) (cent 820.0 220.0) 20)
(mx1 20 (db -45)(db -60) (cent 919.0 220.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1046.0 220.0) 20)
(mx1 20 (db -45)(db -60) (cent 1109.0 220.0) 20) ;*
(mx1 20 (db -45)(db -60) (cent 1200.0 220.0) 20) 

(mx1 20 (db -45)(db -60) (cent 0.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 100.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 220.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 361.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 407.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 442.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 584.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 784.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 820.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 919.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 1046.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 1109.0 560.0) 20)
(mx1 20 (db -45)(db -60) (cent 1200.0 560.0) 20)

(define (foo pitch n) 
  (tl-run
   (seq
    (par
     (leaf* 5 (remains3 n #:dur 10.0 #:range 1200))
     (leaf* 5 (mx1 25 (db -45)(db -60) pitch 20)))
    (leaf* 3 (remains3 (+ n 1) #:dur 10.0 #:range 1200))
    (leaf* 3 (remains3 (+ n 2) #:dur 10.0 #:range 1200))
    (leaf* 3 (remains3 (+ n 3) #:dur 10.0 #:range 1200))
    (leaf* 3 (remains3 (+ n 4) #:dur 10.0 #:range 1200)))))

(define (fuu pitch n) 
  (tl-run
   (par
    (leaf* 5 (mx1 25 (db -45)(db -60) pitch 20))
    (seq
     (leaf* 5 (remains3 n #:dur 10.0 #:range 1200))
     (leaf* 3 (remains3 (- n 1) #:dur 10.0 #:range 1200))
     (leaf* 3 (remains3 (- n 2) #:dur 10.0 #:range 1200))
     (leaf* 3 (remains3 (- n 3) #:dur 10.0 #:range 1200))
     (leaf* 3 (remains3 (- n 4) #:dur 10.0 #:range 1200))))))

(foo 280 7)

(foo 560 9)
(foo (cent 783 560) 11)

(fuu 280 7)

(fuu 560 9)
(fuu (cent 220 560) 10)
(fuu (cent 783 560) 11)

(cent 220)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; scale
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; cents 
'(0.0
  220.7 ;****
  407.1
  584.8 ;****
  783.9 ;****
  919.4
  1109.9
  1200.0) ;**





(rm1 #:dur 30 #:loud (db -30) #:pitch 70.0 #:slope -3 #:dslope -6 #:n 50 #:Lx 9 #:Ly 9)
(rm1 #:dur 30 #:loud (db -30) #:pitch 55.0 #:slope -3 #:dslope -6 #:n 50 #:Lx 9 #:Ly 9)

(rm1 #:dur 30 #:loud (db -35) #:pitch 140.0 #:slope -3 #:dslope -6 #:n 50 #:Lx 9 #:Ly 9)



(rmi1 #:loud (db -50) #:pitch 27.5 #:prange 60)
(rmi1 #:loud (db -50) #:pitch (cent 220 27.5))
(rmi1 #:loud (db -50) #:pitch (cent 407 27.5))
(rmi1 #:loud (db -50) #:pitch (cent 585 27.5))
(rmi1 #:loud (db -50) #:pitch (cent 784 27.5))
(rmi1 #:loud (db -50) #:pitch (cent 919 27.5))
(rmi1 #:loud (db -50) #:pitch (cent 1109 27.5))
(rmi1 #:loud (db -50) #:pitch 55.0)
(rmi1 #:loud (db -50) #:pitch (cent 220 55.0))
(rmi1 #:loud (db -50) #:pitch (cent 407 55.0))
(rmi1 #:loud (db -50) #:pitch (cent 585 55.0))
(rmi1 #:loud (db -50) #:pitch (cent 784 55.0)) 
(rmi1 #:loud (db -50) #:pitch (cent 919 55.0))
(rmi1 #:loud (db -50) #:pitch (cent 1109 55.0))
(rmi1 #:loud (db -50) #:pitch 110.0)
(rmi1 #:loud (db -50) #:pitch (cent 220 110.0))
(rmi1 #:loud (db -50) #:pitch (cent 407 110.0))
(rmi1 #:loud (db -50) #:pitch (cent 585 110.0))
(rmi1 #:loud (db -50) #:pitch (cent 784 110.0)) 
(rmi1 #:loud (db -50) #:pitch (cent 919 110.0))
(rmi1 #:loud (db -50) #:pitch (cent 1109 110.0))
(rmi1 #:loud (db -50) #:pitch 220.0)
(rmi1 #:loud (db -50) #:pitch (cent 220 220.0))
(rmi1 #:loud (db -50) #:pitch (cent 407 220.0))
(rmi1 #:loud (db -50) #:pitch (cent 585 220.0))
(rmi1 #:loud (db -50) #:pitch (cent 784 220.0)) 
(rmi1 #:loud (db -50) #:pitch (cent 919 220.0))
(rmi1 #:loud (db -50) #:pitch (cent 1109 220.0))
(rmi1 #:loud (db -50) #:pitch 440.0)
(rmi1 #:loud (db -50) #:pitch (cent 220 440.0))
(rmi1 #:loud (db -50) #:pitch (cent 407 440.0))
(rmi1 #:loud (db -50) #:pitch (cent 585 440.0))
(rmi1 #:loud (db -50) #:pitch (cent 784 440.0)) 
(rmi1 #:loud (db -50) #:pitch (cent 919 440.0))
(rmi1 #:loud (db -50) #:pitch (cent 1109 220.0))


(rmi1 #:loud (db -40) #:pitch 27.5 #:rf 2 #:prange 4)
(rmi1 #:loud (db -40) #:pitch 27.5 #:rf 4 #:prange 4)
(rmi1 #:loud (db -40) #:pitch 27.5 #:rf 8  #:prange 4)
(rmi1 #:loud (db -45) #:pitch 27.5 #:pdur 2. #:rf 16 #:prange 4)
(rmi1 #:loud (db -45) #:pitch 27.5 #:pdur 0.5 #:rf 16 #:prange 4)
(rmi1 #:loud (db -45) #:pitch 27.5 #:pdur 0.25 #:rf 16 #:prange 4)
(rmi1 #:loud (db -40) #:pitch 27.5 #:rf 32 #:prange 4 #:n 200)
(rmi1 #:loud (db -40) #:pitch 27.5 #:pdur 0.25 #:rf 32 #:prange 4 #:n 200)
(rmi1 #:loud (db -40) #:pitch 27.5 #:rf 64 #:prange 4 #:n 400)
(rmi1 #:loud (db -40) #:pitch 27.5 #:pdur 0.25 #:rf 64 #:prange 4 #:n 400)

(rmi1 #:loud (db -40) #:pitch 55.0 #:rf 1 #:prange 4)
(rmi1 #:loud (db -40) #:pitch 55.0 #:rf 2 #:prange 4)
(rmi1 #:loud (db -40) #:pitch 55.0 #:rf 4 #:prange 4)
(rmi1 #:loud (db -40) #:pitch 55.0 #:rf 8  #:prange 4)
(rmi1 #:loud (db -40) #:pitch 55.0 #:rf 16  #:prange 4)
(rmi1 #:loud (db -45) #:pitch 55.0 #:pdur 2. #:rf 16 #:prange 4)
(rmi1 #:loud (db -45) #:pitch 55.0 #:pdur 0.5 #:rf 16 #:prange 4)
(rmi1 #:loud (db -45) #:pitch 55.0 #:pdur 0.25 #:rf 16 #:prange 4)
(rmi1 #:loud (db -40) #:pitch 55.0 #:rf 32 #:prange 4 #:n 200)
(rmi1 #:loud (db -40) #:pitch 55.0 #:pdur 0.25 #:rf 32 #:prange 4 #:n 200)
(rmi1 #:loud (db -40) #:pitch 55.0 #:rf 64 #:prange 4 #:n 400)
(rmi1 #:loud (db -40) #:pitch 55.0 #:pdur 0.25 #:rf 64 #:prange 4 #:n 400)

(rmi1 #:loud (db -40) #:pitch 110.0 #:rf 8  #:prange 4)

(rmi1 #:loud (db -40) #:pitch 220.0 #:rf 4  #:prange 4)
(rmi1 #:loud (db -40) #:pitch 440.0 #:rf 2  #:prange 4)
(rmi1 #:loud (db -40) #:pitch 880.0 #:rf 1  #:prange 4)


(rmi1 #:loud (db -40) #:pitch 55.0)
(rmi1 #:loud (db -40) #:pitch (cent 220 55.0))
(rmi1 #:loud (db -40) #:pitch 70.0)
(rmi1 #:loud (db -40) #:pitch 110.0)
(rmi1 #:loud (db -40) #:pitch 140.0)
(rmi1 #:loud (db -40) #:pitch 220.0)
(rmi1 #:loud (db -40) #:pitch 280.0)
(rmi1 #:loud (db -40) #:pitch 440.0)
(rmi1 #:loud (db -40) #:pitch 560.0)
(rmi1 #:loud (db -40) #:pitch 880.0)
(rmi1 #:loud (db -40) #:pitch 1120.0)

(rmi1 #:loud (db -40) #:pitch 80.0)
(rmi1 #:loud (db -40) #:pitch 160.0)
(rmi1 #:loud (db -40) #:pitch 320.0)
(rmi1 #:loud (db -40) #:pitch 640.0)

(let ((dur 30)
      (pitch 55.))
  (iter12 #:dur dur
          #:loud_t (const (db -40))
          #:rf_t (const 1.0)
          #:pitch_t (const pitch)
          #:partials (partial-sieve p1 pitch 20)
          #:partial-range_t (const 30.0)
          #:partial-dur_t (bpfun/exp (0.0 5.0)(dur 0.125)) 
          #:betar_t (const 0.3)
          #:density_t (const 500.0)
          #:slope -4
          #:gliss_t (const 0)
          #:azm_t (const 0.0)
          #:dist_t (const 2)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Analyze harmonic relation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (part-lim part lim)
  (list->flvector
   (filter (λ (x) (< x lim))
     (sort (remove-duplicates (flvector->list part)) <))))

(define part-1
  (partial-sieve 
   (rectangular-membrane-partials #:np 25 #:nq 25 #:Lx 1 #:Ly 1) 440.0 20))

(dissonance-plot 
(make-spectra
(filter-partials
  (rectangular-membrane-partials #:np 25 #:nq 25 #:Lx 1 #:Ly 1)
440.0 440.0 (* 440.0 (expt 2 4)) 20)
 -9 440.0))

(flvector-length part-1)

(define part-2 (part-lim part-1 4))

(dissonance-plot (make-spectra part-1 -9 440.0))

(define part-3 (part-lim  (rectangular-membrane-partials #:np 10 #:nq 10 #:Lx 1 #:Ly 1) 5))

(remove-duplicates (flvector->list part-3))

(dissonance-plot  (make-spectra part-3 -9 440.0))


(dissonance-plot 
 (make-spectra 
  (part-lim  
   (rectangular-membrane-partials #:np 10 #:nq 10 #:Lx 1 #:Ly 1)
   4) 
  -9 
880.0))

(dissonance-plot 
 (make-spectra 
  (part-lim  
   (rectangular-membrane-partials #:np 55 #:nq 55 #:Lx 13 #:Ly 26)
   4) 
  -9 
  880.0))


(plot-dissonance (make-spectra part-2 -9 880.0) #:increment 0.001) 

(define scale-1 (find-scale (make-spectra part-2 -12 440.0) #:min-dif 0.01))
(find-scale (make-spectra part-2 -12 440.0) #:min-dif 0.23 #:cent #f)
(rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1))


'(220.68060715167533 584.8186869309085 783.8990256732379)

'(220.68060715167533
  361.23676117387475
  407.1265927276115
  442.24745480668776
  584.8186869309085
  783.8990256732379
  819.6693069743245
  1197.8535214978745)

(define scale-2
'(0.0
  220.68060715167533
  361.23676117387475
  407.1265927276115
  442.24745480668776
  502.6557644483133
  584.8186869309085
  644.4369130525012
  694.8770997991838
  783.8990256732379
  819.6693069743245
  919.3965581439726
  1046.8214242215226
  1109.8806240604683
  1197.8535214978745
  1391.907478752268
  1420.4851139632153
  1519.1936273924596))


(cent 1200 35.0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Dissonance measure
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define part-1 
  (part-lim 
   (partial-sieve 
    (rectangular-membrane-partials #:np 25 #:nq 25 #:Lx 1 #:Ly 1) 440.0 10)
   8))

(make-spectra part-2 -6 80)

(define (unzip/values xs)
  (match xs
    ['() (values '() '())]
    [(cons (list a b) tl)
     (let-values ([(as bs) (unzip/values tl)])
       (values (cons a as) (cons b bs)))]))

(define (foo spec-1 spec-2)
  (let-values (((f1s a1s)(unzip/values spec-1))
               ((f2s a2s)(unzip/values spec-2)))
  (for/sum ((f1 f1s)
            (a1 a1s))
    (for/sum ((f2 f2s)
              (a2 a2s))
      (dissonance-measure f1 f2 a1 a2)))))

(for/list ((s scale-2))
  (foo (make-spectra part-1 -6 (cent 0 440))
       (make-spectra part-1 -6 (cent s 440))))


  
(group-dissonance frequency-list amplitude-list stock-list)


(define (local-dissonance reference-frequency frequency-list reference-amplitude amplitude-list)
  (for/sum ((x frequency-list)
            (y amplitude-list))
    (dissonance-measure x reference-frequency y reference-amplitude)))

(define (group-dissonance frequency-list amplitude-list stock-list)
  (for/sum ((reference-frequency frequency-list)
            (reference-amplitude amplitude-list))
    (+ (local-dissonance reference-frequency stock-list reference-amplitude amplitude-list))))


(require plot)

(plot (lines
       (let ((f0 440.0))
         (for/list ((alpha (in-range 1 2 0.01)))
           (list alpha (dissonance-measure (* f0 alpha) f0 1.0 1.0))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(rm2 #:dur 40.0
     #:loud (db -35) 
     #:pitch 55.0
     #:dist  0.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 30 #:nq 30  #:Lx 1 #:Ly 1)
                 55.0 55.0 220.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 40.0
     #:loud (db -35) 
     #:pitch 80.0
     #:dist  0.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 30 #:nq 30  #:Lx 1 #:Ly 1)
                 80.0 80.0 320.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 40.0
     #:loud (db -35) 
     #:pitch 80.0
     #:dist  0.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 30 #:nq 30  #:Lx 1 #:Ly 1)
                 80.0 160.0 320.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 40.0
     #:loud (db -35) 
     #:pitch 80.0
     #:dist  5.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 30 #:nq 30  #:Lx 1 #:Ly 1)
                 80.0 160.0 640.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 80.0
     #:dist  5.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 30 #:nq 30  #:Lx 1 #:Ly 1)
                 80.0 320.0 640.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 80.0
     #:dist  5.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 30 #:nq 30  #:Lx 1 #:Ly 1)
                 80.0 320.0 1280.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 80.0
     #:dist  5.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 30 #:nq 30  #:Lx 1 #:Ly 1)
                 80.0 640.0 1280.0 40) 
     #:slope  -1
     #:dslope -3)

(rm2 #:dur 30.0
     #:loud (db -30) 
     #:pitch 80.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 40 #:nq 40  #:Lx 1 #:Ly 1)
                 80.0 1280.0 2560.0 40) 
     #:slope  -1 
     #:dslope -2)

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 80.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 80.0 2560.0  5120.0 40) 
     #:slope  -1 
     #:dslope -2)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; ****

(rm2a #:pitch 55.0 #:beta 0.005)
(rm2a #:pitch (cent 220 55) #:beta 0.005)
(rm2a #:pitch (cent 407 55) #:beta 0.005)
(rm2a #:pitch (cent 584 55) #:beta 0.005)
(rm2a #:pitch (cent 784 55) #:beta 0.005)
(rm2a #:pitch (cent 919 55) #:beta 0.005)
(rm2a #:pitch (cent 1109 55) #:beta 0.005)


(rm2a #:pitch 110)
(rm2a #:pitch (cent 220 110))
(rm2a #:pitch (cent 407 110))
(rm2a #:pitch (cent 584 110))
(rm2a #:pitch (cent 791 110))
(rm2a #:pitch (cent 919 110))
(rm2a #:pitch (cent 1109 110))

(rm2a #:pitch 220)
(rm2a #:pitch (cent 220 220))
(rm2a #:pitch (cent 407 220))
(rm2a #:pitch (cent 584 220))
(rm2a #:pitch (cent 784 220))
(rm2a #:pitch (cent 919 220))
(rm2a #:pitch (cent 1109 220))

(rm2a #:pitch 440)
(rm2a #:pitch (cent 220 440))
(rm2a #:pitch (cent 407 440))
(rm2a #:pitch (cent 584 440))
(rm2a #:pitch (cent 791 440))
(rm2a #:pitch (cent 791 440))
(rm2a #:pitch (cent 919 440))
(rm2a #:pitch (cent 1109 440))

(rm2a #:dur 2.5 #:pitch 110)
(rm2a #:dur 2.5 #:pitch (cent 220 110))
(rm2a #:dur 2.5 #:pitch (cent 407 110))
(rm2a #:dur 2.5 #:pitch (cent 584 110))
(rm2a #:dur 2.5 #:pitch (cent 784 110))
(rm2a #:dur 2.5 #:pitch (cent 919 110))
(rm2a #:dur 2.5 #:pitch (cent 1109 110))

(rm2a #:dur 2.5 #:pitch 220)
(rm2a #:dur 2.5 #:pitch (cent 220 220))
(rm2a #:dur 2.5 #:pitch (cent 407 220))
(rm2a #:dur 2.5 #:pitch (cent 584 220))
(rm2a #:dur 2.5 #:pitch (cent 784 220))
(rm2a #:dur 2.5 #:pitch (cent 919 220))
(rm2a #:dur 2.5 #:pitch (cent 1109 220))

(rm2a #:pitch (cent 0 27.5) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 0 27.5) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 0 27.5) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 0 27.5) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 220 27.5) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 220 27.5) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 220 27.5) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 220 27.5) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 407 27.5) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 407 27.5) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 407 27.5) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 407 27.5) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 584 27.5) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 584 27.5) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 584 27.5) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 584 27.5) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 784 27.5) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 784 27.5) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 784 27.5) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 784 27.5) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 919 27.5) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 919 27.5) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 919 27.5) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 919 27.5) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 1109 27.5) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 1109 27.5) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 1109 27.5) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 1109 27.5) #:ratio 8 #:beta 0.005)


(rm2a #:pitch (cent 0 55) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 0 55) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 0 55) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 0 55) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 220 55) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 220 55) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 220 55) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 220 55) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 407 55) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 407 55) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 407 55) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 407 55) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 407 55) #:ratio 2 #:range 2 #:beta 0.005)
(rm2a #:pitch (cent 407 55) #:ratio 4 #:range 2 #:beta 0.005)
(rm2a #:pitch (cent 407 55) #:ratio 8 #:range 2 #:beta 0.005)
(rm2a #:pitch (cent 407 55) #:ratio 12 #:range 2 #:beta 0.005)

(rm2a #:pitch (cent 584 55) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 584 55) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 584 55) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 584 55) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 784 55) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 784 55) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 784 55) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 784 55) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 919 55) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 919 55) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 919 55) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 919 55) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 1109 55) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 1109 55) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 1109 55) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 1109 55) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 0 110) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 0 110) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 0 110) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 0 110) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 220 110) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 220 110) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 220 110) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 220 110) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 407 110) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 407 110) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 407 110) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 407 110) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 584 110) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 584 110) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 584 110) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 584 110) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 784 110) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 784 110) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 784 110) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 784 110) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 919 110) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 919 110) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 919 110) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 919 110) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 1109 110) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 1109 110) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 1109 110) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 1109 110) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 0 220) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 0 220) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 0 220) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 0 220) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 220 220) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 220 220) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 220 220) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 220 220) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 407 220) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 407 220) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 407 220) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 407 220) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 584 220) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 584 220) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 584 220) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 584 220) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 784 220) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 784 220) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 784 220) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 784 220) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 919 220) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 919 220) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 919 220) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 919 220) #:ratio 8 #:beta 0.005)

(rm2a #:pitch (cent 1109 220) #:ratio 1 #:range 16 #:beta 0.005)
(rm2a #:pitch (cent 1109 220) #:ratio 2 #:beta 0.005)
(rm2a #:pitch (cent 1109 220) #:ratio 4 #:beta 0.005)
(rm2a #:pitch (cent 1109 220) #:ratio 8 #:beta 0.005)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 320.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 320.0 320.0 640.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 20.0
     #:loud (db -35) 
     #:pitch 320.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 320.0 320.0 1280.0 40) 
     #:slope  -1 
     #:dslope -3)

(let ((pitch (cent 223 320)))
  (rm2 #:dur 20.0
       #:loud (db -35) 
       #:pitch pitch
       #:dist  10.0
       #:partials (filter-partials 
                   (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                   pitch pitch (* 4.0 pitch) 40) 
       #:slope  -1 
       #:dslope -3))

;(cent 407 320)
(let ((pitch (cent 410 320)))
  (rm2 #:dur 20.0
       #:loud (db -35) 
       #:pitch pitch
       #:dist  10.0
       #:partials (filter-partials 
                   (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                   pitch pitch (* 4.0 pitch) 40) 
       #:slope  -1 
       #:dslope -3))

(let ((pitch (cent 584 320)))
  (rm2 #:dur 20.0
       #:loud (db -35) 
       #:pitch pitch
       #:dist  10.0
       #:partials (filter-partials 
                   (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                   pitch pitch (* 4.0 pitch) 40) 
       #:slope  -1 
       #:dslope -3))

(let ((pitch (cent 791 320)))
  (rm2 #:dur 20.0
       #:loud (db -35) 
       #:pitch pitch
       #:dist  10.0
       #:partials (filter-partials 
                   (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                   pitch pitch (* 4.0 pitch) 40) 
       #:slope  -1 
       #:dslope -3))

(let ((pitch (cent 919 320)))
  (rm2 #:dur 20.0
       #:loud (db -35) 
       #:pitch pitch
       #:dist  10.0
       #:partials (filter-partials 
                   (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                   pitch pitch (* 4.0 pitch) 40) 
       #:slope  -1 
       #:dslope -3))

(let ((pitch (cent 1109 320)))
  (rm2 #:dur 20.0
       #:loud (db -35) 
       #:pitch pitch
       #:dist  10.0
       #:partials (filter-partials 
                   (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                   pitch pitch (* 4.0 pitch) 40) 
       #:slope  -1 
       #:dslope -3))

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 320.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 320.0 640.0 1280.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 320.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 320.0 1280.0 2560.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 320.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 320.0 2560.0  5120.0 40) 
     #:slope  -1 
     #:dslope -3)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 640.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 640.0 640.0 1280.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 30.0
     #:loud (db -35) 
     #:pitch 640.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 640.0 640.0 2560.0 40) 
     #:slope  -3 
     #:dslope -6)

(rm2 #:dur 60.0
     #:loud (db -35) 
     #:pitch 640.0
     #:dist  10.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 640.0 1280.0 2560.0 40) 
     #:slope  -1 
     #:dslope -3)

(rm2 #:dur 60.0
     #:loud (db -35) 
     #:pitch 640.0
     #:dist  20.0
     #:partials (filter-partials 
                 (rectangular-membrane-partials #:np 60 #:nq 60  #:Lx 1 #:Ly 1)
                 640.0 2560.0  5120.0 40) 
     #:slope  -1 
     #:dslope -3)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(rm1 #:dur 2 #:pitch (cent 0.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 220.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 407.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 584.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 784.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 919.0 110.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 1109.0 110.0) #:Lx 1 #:Ly 1)

(rm1 #:dur 2 #:pitch (cent 0.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 220.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 407.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 584.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 784.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 919.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 1109.0 320.0) #:Lx 1 #:Ly 1)
(rm1 #:dur 2 #:pitch (cent 1200.0 320.0) #:Lx 1 #:Ly 1)

(lambda (dur loud pitch t) (rm1 #:dur dur #:loud loud #:pitch pitch #:Lx 1 #:Ly 1))

 (rm1 #:dur (dur 20.0) #:loud (loud (db -35)) 
             #:pitch (pitch 880.0) #:dist (dist 0.0)
             #:n (n 25)
             #:m (m 20)
             #:slope (slope -5) #:dslope (dslope -10)
             #:Lx (Lx 1) #:Ly (Ly 1))

curry
random
(require racket/random
         plums/random)

(define s1 (for/list ((s scale-1)) (cent->ratio s)))
(define s2 (append s1 (for/list ((s s1)) (* s 2)) '(4.0)))

(reverse (for/list ((i (in-range 1 6))) (/ 1.0 i)))

(define (perc-seq1 #:dur (dur 10.0)
             #:pdur (pdur (const 2.5))
             #:density (density (const 2.0))
             #:rythm (rythm (reverse (for/list ((i (in-range 1 6))) (/ 1.0 i))))
             #:pitch_t (pitch (const 320.0))
             #:break_t (break (const #f))
             #:loud_t (loudness (const (db -45)))
             #:scale (scale (for/list ((i (in-range 12))) (cent (* 100 i))))
             #:model (model 
                      (lambda (dur loud pitch t) 
                        (rm1 #:dur dur #:loud loud 
                             #:pitch pitch #:Lx 1 #:Ly 1))))
  (for/time (t gt dur (break))
            ([rfreq (first (random-sample scale 1))]
             [loud (loudness t)]
             [freq (* (pitch t) rfreq)]
             [r  (quantize-discrete 
                  (list->flvector rythm)
                  (ran:log2 (first rythm) (last rythm)))]
             [pdur (* (pdur t) r)])
            (printf "t: ~a pdur: ~a loud: ~adB freq: ~a~n"
                    t pdur (rms->db loud) freq)
            (model pdur loud freq t) 
            (delay (ran:exp (/ pdur (density t))))))

(define (foo2 #:dur (dur 10.0)
             #:pdur (pdur (const 2.5))
             #:density (density (const 2.0))
             #:rythm (rythm (reverse (for/list ((i (in-range 1 6))) (/ 1.0 i))))
             #:pitch_t (pitch (const 320.0))
             #:break_t (break (const #f))
             #:loud_t (loudness (const (db -45)))
             #:dist_t (dist (const 5.0))
             #:azm_t (azm (const 0.0))
             #:scale (scale (for/list ((i (in-range 12))) (cent (* 100 i))))
             #:model (model 
                      (lambda (dur loud pitch dist azm t) 
                        (rm1 #:dur dur #:loud loud 
                             #:pitch pitch #:Lx 1 #:Ly 1))))

  (for/time (t gt dur (break))
            ([rfreq (first (random-sample scale 1))]
             [loud (loudness t)]
             [freq (* (pitch t) rfreq)]
             [r  (quantize-discrete 
                  (list->flvector rythm)
                  (ran:log2 (first rythm) (last rythm)))]
             [pdur (* (pdur t) r)]
             [dist (dist t)]
             [azm (azm t)])
            (printf "t: ~a r: ~a pdur: ~a loud: ~adB freq: ~a~n"
                    t pdur r (rms->db loud) freq)
            (model pdur loud freq dist azm t) 
            (delay (/ pdur (density t)))))

(begin
  (foo2  #:dur 15.0
         #:pdur (const 8.0)
         #:rythm (reverse (for/list ((i (in-range 2 4))) (/ 1.0 i)))
         #:model (lambda (dur loud pitch dist azm t) 
                   (rm2a #:loud loud #:dur dur #:pitch pitch #:dist dist #:azm azm))
         #:density (const 8.0)
         #:loud_t (const (db -35)) 
         #:pitch_t (const 220)
         #:azm_t (const 0.5)
         #:dist_t (const 1.0)
         #:scale s2)
  (foo2  #:dur 15.0
         #:pdur (const 8.0)
         #:rythm (reverse (for/list ((i (in-range 2 4))) (/ 1.0 i)))
         #:model (lambda (dur loud pitch dist azm t) 
                   (rm2a #:loud loud #:dur dur #:pitch pitch #:dist dist #:azm azm))
         #:density (const 8.0)
         #:loud_t (const (db -35)) 
         #:pitch_t (const 330)
         #:azm_t (const -0.5)
         #:dist_t (const 1.0)
         #:scale s2))

(begin
  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -35)) 
        #:pitch_t (const 160)
        #:scale s1)

  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 4.0)
        #:loud_t (const (db -40)) 
        #:pitch_t (const 320)
        #:scale s2))

(let ((f0 80))
  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -38)) 
        #:pitch_t (const (* f0 (expt 2 1)))
        #:scale s1)

  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 2)))
        #:scale s2)

  (perc-seq1  #:dur 15.0
        #:pdur (const 6.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 3)))
        #:scale s2))

(let ((f0 110))
  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -38)) 
        #:pitch_t (const (* f0 (expt 2 0)))
        #:scale s1)

  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 1)))
        #:scale s2)

  (perc-seq1  #:dur 15.0
        #:pdur (const 6.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 2)))
        #:scale s2))

(let ((f0 220))
  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -38)) 
        #:pitch_t (const (* f0 (expt 2 0)))
        #:scale s1)

  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 1)))
        #:scale s2)

  (perc-seq1  #:dur 15.0
        #:pdur (const 6.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 2)))
        #:scale s2))

(let ((f0 440))
  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -38)) 
        #:pitch_t (const (* f0 (expt 2 0)))
        #:scale s1)

  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 1)))
        #:scale s2)

  (perc-seq1  #:dur 15.0
        #:pdur (const 6.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 2)))
        #:scale s2))

(let ((f0 110))
  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 6.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 2)))
        #:scale s2)
  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 8.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 3)))
        #:scale s2))

;100
;110
;120
(let ((f0 110))
  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -38)) 
        #:pitch_t (const (* f0 (expt 2 0)))
        #:scale s1)

  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -38)) 
        #:pitch_t (const (* f0 (expt 2 1)))
        #:scale s1)

  (perc-seq1  #:dur 15.0
        #:pdur (const 8.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 2)))
        #:scale s2)

  (perc-seq1  #:dur 15.0
        #:pdur (const 6.0)
        #:density (const 4.0)
        #:loud_t (const (db -43)) 
        #:pitch_t (const (* f0 (expt 2 3)))
        #:scale s2))

(let ((f0 110))
  (perc-seq1  #:dur 15.0
        #:pdur (const 32.0)
        #:density (const 8.0)
        #:loud_t (const (db -38)) 
        #:pitch_t (const (* f0 (expt 2 0)))
        #:scale s2))

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))

(define scale-2 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))


(let ((pv (list->flvector (reverse (for/list ((i (in-range 1 6))) (/ 1.0 i)))))
      (dmin 0.1)
      (dmax 1.0))
  (quantize-discrete pv (ran:log2 dmin dmax)))


(require plums/wb/wb-markov-1)


(grep "quantize-discrete"  'plums)
(grep "quantize-discrete")
; -> "../plums/racket/sound-models/iteration.rkt:246:

(define s1 (for/list ((s scale-1)) (cent->ratio s)))
(define s2 (append s1 (for/list ((s s1)) (* s 2)) '(4.0)))

(let ((n (length s2)))
  (for/list ((i (in-range n)))
    (for/list ((j (in-range n)))
      (/ 1 n))))


(in-permutations lst)

(markov-make  '((0.9 0.1)
                (0.4 0.6)))


;;;............................................................... Percussion ...

(imp1 #:dur 18.0 #:loud (db -20) #:pitch 27.5
      #:beta 0.004
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 80 #:nq 80 #:Lx 9 #:Ly 5)
                27.5 20)
      #:slope -7
      #:dslope -4 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 10.0)

(imp1 #:dur 15.0 #:loud (db -30) #:pitch 55.0
      #:beta 0.002
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 40 #:nq 40 #:Lx 9 #:Ly 5)
                55.0 20)
      #:slope -6
      #:dslope -3 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 1.0)

(imp1 #:dur 3.0 #:loud (db -30) #:pitch 80.0
      #:beta 0.002
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 30 #:nq 30 #:Lx 9 #:Ly 5)
                80.0 20)
      #:slope -7
      #:dslope -3 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 1.0)

(imp1 #:dur 1.7 #:loud (db -20) #:pitch 110.0
      #:beta 0.002
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 30 #:nq 30 #:Lx 9 #:Ly 7)
                110.0 20)
      #:slope -9
      #:dslope -3 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 1.0)

(imp1 #:dur 1.2 #:loud (db -20) #:pitch 220.0
      #:beta 0.002
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 30 #:nq 30 #:Lx 9 #:Ly 7)
                220.0 20)
      #:slope -9
      #:dslope -3 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 1.0)

(imp1 #:dur .8 #:loud (db -20) #:pitch 440.0
      #:beta 0.002
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 20 #:nq 20 #:Lx 9 #:Ly 7)
                440.0 20)
      #:slope -12
      #:dslope -3 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 1.0)

(imp1 #:dur 0.5 #:loud (db -20) #:pitch 880.0
      #:beta 0.002
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 20 #:nq 20 #:Lx 9 #:Ly 7)
                880.0 20)
      #:slope -12
      #:dslope -3 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 1.0)

(imp1 #:dur 0.4 #:loud (db -24) #:pitch 1760.0
      #:beta 0.002
      #:part (partial-sieve 
               (rectangular-membrane-partials #:np 10 #:nq 10 #:Lx 9 #:Ly 7)
                1760.0 20)
      #:slope -12
      #:dslope -3 
      #:gliss 0.0
      #:azm 0.0 
      #:dist 1.0)

|#
