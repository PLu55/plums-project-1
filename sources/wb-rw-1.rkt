#lang racket

(provide (except-out (all-defined-out)))

(require  plums/base
         plums/random
         plums/math
         plums/sound-model
         "../sound-models/rect-mem.rkt"
         "../sound-models/rm.rkt")

(define (repeat-scale scale n (base 2))
  (for*/list ((i (in-range n))
              (c scale))
    (* (expt base i)(cent c)))) 

(define (repeat-cent scale n (base 1200))
  (for*/list ((i (in-range n))
              (c scale))
    (+ (* base i) c))) 

#|
(plums-init #:except '(open-stage-control))
(repeat-cent '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0) 2)

(rw-m1  #:f0_t (const (cent 0 110))
        #:density_t (const 2.0) 
        #:pitch-speed_t (const 0.4))

(rw-m1  #:dur 10.0
        #:f0_t (const (cent 0 110))
        #:scale (repeat-cent scale-1 3)
        #:density_t (const 1.0) 
        #:pitch-speed_t (const 0.4)
        #:pitch-high_t (const 4)
        #:model
                 (lambda (dur loud pitch dist azm t) 
                   (rm2a #:dur 4.0 #:loud loud
                         #:beta 0.01 
                         #:pitch pitch #:ratio 1 #:range 4)))
;***
(rw-m2  #:dur 10.0
        #:f0 (cent 0 110.0)
        #:density_t (const 2.0)
        #:betar_t (const 0.01)
        #:pitch-speed_t (const 0.4)
        #:pitch_t (λ (t) (values 2 16))
        #:pitch-range_t (const 2)
        #:model (lambda (dur loud f0 pitch p-range dist azm betar t) 
                  (rm2a #:dur 5.0 
                        #:loud loud
                        #:dist dist
                        #:beta betar
                        #:pitch f0 
                        #:azm azm
                        #:ratio pitch #:range p-range)))

(rw-m2  #:dur 10.0
        #:f0 (cent 791 110.0)
        #:pdur_t (const 0.5)
        #:betar_t (const 0.01) 
        #:density_t (const 8.0)
        #:pitch-speed_t (const 0.4)
        #:pitch_t (λ (t) (values 2 8))
        #:pitch-range_t (const 2)
        #:model (lambda (pdur loud f0 pitch p-range dist azm betar t) 
                  (rm2a #:dur pdur 
                        #:loud loud
                        #:dist dist
                        #:beta betar
                        #:pitch f0 
                        #:azm azm
                        #:ratio pitch #:range p-range)))

(rw-m2  #:dur 10.0
        #:f0 (cent 0 110.0)
        #:betar_t (const 0.01) 
        #:density_t (const 2.0) 
        #:pitch-speed_t (const 0.4)
        #:pitch_t (λ (t) (values 2 16))
        #:pitch-range_t (const 2)
        #:model (lambda (dur loud f0 pitch p-range dist azm betar t) 
                  (rm2a #:dur 5.0 #:loud loud 
                        #:beta betar
                        #:pitch f0 
                        #:ratio pitch
                        #:range p-range)))

(rw-m2  #:dur 10.0
        #:f0(cent 0 220.0)
        #:density_t (const 2.0) 
        #:betar_t (const 0.01) 
        #:pitch-speed_t (const 0.4)
        #:pitch_t (λ (t) (values 2 8))
        #:pitch-range_t (const 2)
        #:model (lambda (dur loud f0 pitch p-range dist azm betar t) 
                   (rm2a #:dur 5.0 #:loud loud 
                         #:beta betar
                         #:pitch f0 
                         #:ratio pitch 
                         #:range p-range)))

(rw-m2  #:dur 10.0
        #:f0 (cent 0 110)
        #:density_t (const 2.0)
        #:betar_t (const 0.01) 
        #:pitch-speed_t (const 0.2)
        #:pitch_t (λ (t) (values 4 16))
        #:pitch-range_t (const (cent 400))
        #:model (lambda (dur loud f0 pitch p-range dist azm betar t) 
                  (rm2a #:dur 5.0 #:loud loud 
                        #:beta betar
                        #:pitch f0 
                        #:ratio pitch 
                        #:range p-range)))
;;;***
(rw-m2  #:dur 20.0
        #:f0 (cent 791 55)
        #:density_t (const 0.5)
        #:betar_t (const 5.0) 
        #:pitch-speed_t (const 0.4)
        #:pitch_t (λ (t) (values 2 8))
        #:dist_t (λ (t) (values 5.0 5.0))
        #:pitch-range_t (const 2)
        #:model (lambda (dur loud f0 pitch p-range dist azm betar t) 
                  (rm2a #:dur 40.0 
                        #:loud loud 
                        #:beta betar
                        #:pitch f0 
                        #:ratio pitch 
                        #:range p-range 
                        #:n 5)))

(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (cent 0 110.) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 110.) #:beta 4.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 110.) #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 110.) #:beta 2.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 110.) #:p-high 16.0 #:beta 8.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 110.) #:p-high 16.0 #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 110.) #:p-high 16.0 #:beta 2.0 #:density 2.0)


(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (cent 791 55.) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55.) #:beta 4.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55.) #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55.) #:beta 2.0 #:density 2.0)
(rw-m2a #:loud (db -30) #:dur 20.0 #:f0 (cent 791 55.) #:p-high 16 #:beta 4.0 #:density 2.0)

(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (cent 407 55.) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 407 55.) #:beta 4.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 407 55.) #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -30) #:dur 20.0 #:f0 (cent 407 55.) #:p-high 16 #:beta 4.0 #:density 2.0)

(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (cent 0 55.) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 55.) #:beta 4.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 55.) #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 55.) #:beta 2.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 55.) #:p-high 16 #:beta 8.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 55.) #:p-high 16 #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 55.) #:p-high 16 #:beta 2.0 #:density 2.0)

(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 55.) #:beta 2.0 #:density 4.0)

(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 0 27.5) #:beta 2.0 #:density 4.0)

(quantize-discrete scale-1)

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


(define (eqv-state? a b (eps 1.e-6))
  ;(printf "~a ~a~n" a b)
  (and (eq? (car a)(car b))
       (for/and ((v1 (cdr a))
                 (v2 (cdr b)))
         (< (abs (- v1 v2)) 
            (* eps 
               (expt 10 
                  (if (zero? v1)
                      0
                      (order-of-magnitude (abs v1)))))))))

(define (compare-ctrl-state-dumps a b (eps 1.e-6))
  (for/fold ((r '())
             #:result (reverse r))
            ((a a)(b b))
    (if (eqv-state? a b eps)
        r
        (cons (list a b) r))))

;control-state-dump-compare
(compare-ctrl-state-dumps
 '((pdur 6.394377127605188)
   (attack 0.010979999776929619)
   (density 22.42938460143573)
   (loud -41.323580010684836)
   (f0 110.0)
   (p-start 1.0)
   (p-H 0.7500000000000001)
   (pitch 1.0 8.382059038634996)
   (p-range 2.2125399220975446)
   (p-speed 5.231007507397951)
   (d-start 19.999999999999996)
   (d-H 0.7500000000000001)
   (dist 1.1954745643405416 8.995567165058802)
   (d-speed 4.411753676612675)
   (d-warp 0.19999999999999996)
   (a-start 0.0)
   (a-H 0.7500000000000001)
   (azm -3.141592653589793 3.141592653589793)
   (a-speed 1.0000000000000004))
 '((pdur 6.394377127605188)
   (attack 0.010979999776929619)
   (density 0.5251508082011266)
   (loud -36.73847469456874)
   (f0 110.0)
   (p-start 1.0)
   (p-H 0.7499999999999999)
   (pitch 1.0 8.382059038634992)
   (p-range 2.2125399220975446)
   (p-speed 5.231007507397951)
   (d-start 19.999999999999996)
   (d-H 0.7499999999999999)
   (dist 12.07683523391825 17.678258710766794)
   (d-speed 2.0892960964446448)
   (d-warp 0.19999999999999996)
   (a-start 0.0)
   (a-H 0.7499999999999999)
   (azm -3.141592653589793 3.141592653589793)
   (a-speed 1.0000000000000004))
 1e-6)

  
 (eqv-state? '(a-H 0.7500000000000001) '(a-H 0.7499999999999999) 1e-14)
(order-of-magnitude 100)
|#
