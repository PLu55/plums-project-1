#lang racket/base

(provide (except-out (all-defined-out)))

(require plums/base
         plums/random
         plums/math
         plums/sound-model
         "rm.rkt")

 ;;; Scale for rectangulare membranes
;;; (784 beats better with 791)
(define scale-1 '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0))
(define scale-2 
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 791.0 820.0 919.0 1046.0 1109.0))
  
;;; Second order random walk process using fractional brownian (fbm)
;;; motion. It takes a sound-model distribut it exponatialy in time
;;; with quantized fbm process for pitch and fbm processes for
;;; spatialization (azmuth and distance).
(def-sound-model (rw-m1 #:dur (dur 5.0)
                        #:break_t (break (const #f))
                        #:loud_t (loud_t (const (db -30)))
                        #:f0_t (f0_t (const (cent 0 110)))
                        #:scale (scale scale-1)
                        #:model (model 
                                 (lambda (dur loud pitch dist azm t) 
                                   (rm1 #:dur dur #:loud loud 
                                        #:pitch pitch #:Lx 1 #:Ly 1)))
                        #:density_t (density_t (const 5.0))
                        #:betar_t (betar (const 0.3))
                        #:pitch-start (pitch-start 1.0)
                        #:pitch-H (pitch-H 0.5)
                        #:pitch-warp (pitch-warp 0.0)
                        #:pitch-low_t (pitch-low (const 1.0))
                        #:pitch-high_t (pitch-high (const 2.0))
                        #:pitch-speed_t (pitch-speed (const 1.0))
                        #:azm-start (azm-start 0.0)
                        #:azm-H (azm-H 0.5)
                        #:azm-speed_t (azm-speed (const 0.1))
                        #:azm-low_t (azm-low #f)
                        #:azm-high_t (azm-high #f)
                        #:azm-center_t (azm-center (const 0.0))
                        #:azm-range_t (azm-range (const pi))
                        #:azm-circular? (azm-circular #f)
                        #:dist-start (dist-start 20.0)
                        #:dist-H (dist-H 0.5)
                        #:dist-speed_t (dist-speed (const 0.1))
                        #:dist-warp (dist-warp -0.1)
                        #:dist-low_t (dist-low (const 1.0))
                        #:dist-high_t (dist-high (const 20.0)))
  (define-values (azm-a azm-b)
    (if (or azm-low azm-high)
        (values
         (or azm-low (const (- pi)))
         (or azm-high (const pi)))
        (values
         (lambda (t) (- (azm-center t) (azm-range t)))
         (lambda (t) (+ (azm-center t) (azm-range t))))))
  (define pitch_t (ran:fbm^2 #:start-position pitch-start
                             #:H pitch-H
                             #:speed_t pitch-speed
                             #:lower-limit_t pitch-low
                             #:upper-limit_t pitch-high
                             #:warp pitch-warp))
  (define azm_t (ran:fbm #:start-position azm-start
                         #:H azm-H
                         #:speed_t azm-speed
                         #:lower-limit_t azm-a
                         #:upper-limit_t azm-b
                         #:circular? azm-circular))
  (define dist_t (ran:fbm^2 #:start-position dist-start
                            #:H dist-H
                            #:speed_t dist-speed
                            #:warp dist-warp
                            #:lower-limit_t dist-low
                            #:upper-limit_t dist-high))
  (define fr (for/list ((c scale))(cent c)))
  (for/time (t gt dur (break))
    ([pitch (* (f0_t t)
               (quantize-discrete fr (pitch_t t)))]
     [azm (azm_t t)]
     [dist (dist_t t)])
    ;(printf "t: ~a pitch: ~a azm: ~a dist: ~a~n" t pitch azm dist)
    (model dur (loud_t t) pitch dist azm t) 
    (delay (ran:exp (/ (density_t t))))))

(def-sound-model (rw-m2 #:dur (dur 5.0)
                        #:break_t (break (const #f))
                        #:loud_t (loud #:exp 0.0001 0.1 0.01)
                        ;#:f0_t (f0 55.0 440.0 110.0 #:exp)            ; -> fpitch
                        #:f0 (f0 110.0) 
                        #:model (model
                                 (lambda (pdur loud f0 pitch p-range dist azm betar t) 
                                   (rm2a #:dur pdur
                                         #:loud loud
                                         #:dist dist
                                         #:azm azm
                                         #:beta betar
                                         #:pitch f0
                                         #:ratio pitch
                                         #:range 2
                                         #:n 5)))
                        #:pdur_t (pdur #:exp 0.1 60.0 10.0)
                        #:density_t (density #:exp 0.1 2000.0 10.0)
                        #:betar_t (betar 0.001 0.999 0.3)
                        
                        #:pitch-start (pitch-start #:exp #:static 1.0 100.0 1.0)
                        #:pitch_t (pitch  #:range #:exp 1.0 100.0 1.0 2.0)
                        #:pitch-H (pitch-H #:static 0.0 1.0 0.75)
                        #:pitch-warp (pitch-warp #:static -1.0 1.0 0.0)
                        #:pitch-speed_t (pitch-speed #:exp 0.2 100.0 5.0)
                        #:pitch-range_t (pitch-range #:exp 1.0 5.0 2.0)

                        #:azm-start (azm-start #:static -pi pi 0.0)
                        #:azm-low_t (azm-low #f)
                        #:azm-high_t (azm-high #f)
                        #:azm-center_t (azm-center -pi pi 0.0)
                        #:azm-range_t (azm-range  0 pi pi)
                        #:azm-speed_t (azm-speed #:exp 0.01 40.0 1.0)
                        #:azm-H (azm-H #:static 0.0 1.0 0.75)
                        #:azm-warp (azm-warp #:static -1.0 1.0 0.2)
                        #:azm-circular? (azm-circular #f)
                        
                        #:dist-start (dist-start #:exp #:static 1.0 20.0 20.0)
                        #:dist_t (dist #:range #:exp 0.99 20.0 0.99 20)
                        #:dist-speed_t (dist-speed #:exp 0.1 500.0 1.0)
                        #:dist-H (dist-H #:static 0.0 1.0 0.75)
                        #:dist-warp (dist-warp #:static -1.0 1.0 0.2))
  (with-split-behavior ((pitch pitch-low pitch-high)
                        (dist dist-low dist-high))
    (define-values (azm-a azm-b)
      (if (or azm-low azm-high)
          (values
           (or azm-low (const (- pi)))
           (or azm-high (const pi)))
          (values
           (lambda (t) (- (azm-center t) (azm-range t)))
           (lambda (t) (+ (azm-center t) (azm-range t))))))
    (define pitch_t (ran:fbm^2 #:start-position pitch-start
                               #:lower-limit_t pitch-low
                               #:upper-limit_t pitch-high
                               #:H pitch-H
                               #:warp pitch-warp
                               #:speed_t pitch-speed))
    (define azm_t (ran:fbm #:start-position azm-start
                           #:lower-limit_t azm-a
                           #:upper-limit_t azm-b
                           #:H azm-H
                           #:warp azm-warp
                           #:speed_t azm-speed
                           #:circular? azm-circular))
    (define dist_t (ran:fbm^2 #:start-position dist-start
                              #:lower-limit_t dist-low
                              #:upper-limit_t dist-high
                              #:speed_t dist-speed
                              #:H dist-H
                              #:warp dist-warp))
    (for/time (t gt dur (break))
      (
       ;[f0 (f0 t)]
       [pdur (pdur t)]
       [pitch (pitch_t t)]
       [pitch-range (pitch-range t)]
       [azm (azm_t t)]
       [dist (dist_t t)]
       [betar (betar t)])
      ;(printf "t: ~a pitch: ~a dist ~a  azm: ~a~n" t pitch dist azm )
      (model pdur (loud t) f0 pitch pitch-range (if (< dist 1.0) 0.0 dist) azm betar t) 
      (delay (ran:exp (/ (density t)))))))

(define (repeat-scale scale n (base 2))
  (for*/list ((i (in-range n))
              (c scale))
    (* (expt base i)(cent c)))) 

(define (repeat-cent scale n (base 1200))
  (for*/list ((i (in-range n))
              (c scale))
    (+ (* base i) c))) 

(def-sound-model (rw-m2a #:dur (dur 20.0)
                         #:beta (beta 8.0)
                         #:pitch-range (pitch-range 2.0)
                         #:density (density 1.0)
                         #:loud (loud (db -40))
                         #:dist (dist 5.0)
                         #:azm (azm 0.0)
                         #:f0 (f0 55.0)
                         #:pdur (pdur 60.0)
                         #:p-high (p-high 8.0)
                         #:n (n 5))
  (rw-m2  #:dur dur
          #:loud_t (const loud)
          ;#:f0_t (const f0)
          #:f0 f0
          #:pdur_t (const pdur)
          #:betar_t (const beta)
          #:density_t (const density) 
          #:pitch-speed_t (const 0.4)
          #:pitch_t (λ (t) (values 2 p-high))
          #:pitch-range_t (const pitch-range)
          #:dist_t (λ (t) (values (max 0.0 (-  dist 0.1)) (+ dist 0.01)))
          #:azm-center_t (const azm)
          #:azm-range_t (const 0.02)
          #:model (lambda (pdur loud f0 pitch pitch-range dist azm betar t) 
                    (rm2a #:dur pdur
                          #:loud loud
                          #:dist dist
                          #:azm azm
                          #:beta betar
                          #:pitch f0
                          #:ratio pitch
                          #:range pitch-range
                          #:n n))))

(define rm-m2a rw-m2a)

(module+ examples
  ;(plums-init #:except '(open-stage-control))
  ;;; rw-m1 ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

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

  ;;; rw-m2 ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  (define (rw-m2-model pdur loud f0 pitch p-range dist azm betar t) 
    (rm2a #:dur pdur 
          #:loud loud
          #:dist dist
          #:beta betar
          #:pitch f0 
          #:azm azm
          #:ratio pitch #:range p-range))
 
  ;***
  (rw-m2  #:dur 10.0
          #:f0 (cent 0 110.0)
          #:pdur_t (const 5.0)
          #:density_t (const 2.0)
          #:betar_t (const 0.01)
          #:pitch-speed_t (const 0.4)
          #:pitch_t (λ (t) (values 2 16))
          #:pitch-range_t (const 2)
          #:model rw-m2-model)

  (rw-m2  #:dur 10.0
          #:f0 (cent 791 110.0)
          #:pdur_t (const 0.5)
          #:betar_t (const 0.01) 
          #:density_t (const 8.0)
          #:pitch-speed_t (const 0.4)
          #:pitch_t (λ (t) (values 2 8))
          #:pitch-range_t (const 2)
          #:model rw-m2-model)

  (rw-m2  #:dur 10.0
          #:f0 (cent 0 110.0)
          #:pdur_t (const 5.0)
          #:betar_t (const 0.01) 
          #:density_t (const 2.0) 
          #:pitch-speed_t (const 0.4)
          #:pitch_t (λ (t) (values 2 16))
          #:pitch-range_t (const 2)
          #:model rw-m2-model)

  (rw-m2  #:dur 10.0
          #:f0 (cent 0 220.0)
          #:pdur_t (const 5.0)
          #:density_t (const 2.0) 
          #:betar_t (const 0.01) 
          #:pitch-speed_t (const 0.4)
          #:pitch_t (λ (t) (values 2 8))
          #:pitch-range_t (const 2)
          #:model rw-m2-model)

  (rw-m2  #:dur 10.0
          #:f0 (cent 0 110.0)
          #:pdur_t (const 5.0)
          #:density_t (const 2.0)
          #:betar_t (const 0.01) 
          #:pitch-speed_t (const 0.2)
          #:pitch_t (λ (t) (values 4 16))
          #:pitch-range_t (const (cent 400))
          #:model rw-m2-model)
  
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
  
  ;;; rw-m2a ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  
  (rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (cent 0 110.) #:beta 8.0 #:density 1.0 #:n 5)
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


  )

