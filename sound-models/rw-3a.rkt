#lang racket/base

;;; Third order random walk structure
;;;
;;; Work in progress!
;;; This implements a third order sound model.
;;;
;;; Ideas:
;;; ======  
;;;   
;;; Second level model has range parameters for pitch, dist and azm,
;;; first level defineds where the range starts.

(provide (all-defined-out))

(require racket/class
         racket/math
         racket/function
         racket/format
         (except-in plums/base log2)
         plums/sound-model
         plums/math
         plums/random
         plums/sound-model/repository/partials
         (except-in "rect-mem.rkt" scale-1 scale-2)
         "rw.rkt"
         "rw-m.rkt"
         "rm.rkt"
         )

(def-sound-model (rw-m3a #:dur (dur 5.0)
                         #:break_t (break (const #f))
                         #:loud_t (loud #:exp 0.0001 0.1 0.01)
                         #:pdur_t (pdur #:exp 0.1 60.0 5.0)
                         #:density_t (density  #:exp 0.1 2000.0 2.0)
                         #:f0 (f0 440)
                         ;; #:betar_t (betar 0.001 0.999 0.3)
                         
                         #:model-2 (model-2 
                                    (λ (pdur loud f0 pitch p-range dist azm betar t)
                                      #;(printf "rw-m3:model-2  ~a ~a ~a ~a ~a ~a ~a ~a ~a~n"
                                                pdur loud f0 pitch p-range dist azm betar t)
                                      (rm2a #:dur pdur
                                            #:loud loud
                                            #:dist dist
                                            #:azm azm
                                            #:beta betar
                                            #:pitch f0
                                            #:ratio pitch
                                            #:range 2
                                            #:n 5)))

                         #:pdur-2_t (pdur-2 #:exp 0.1 60.0 1.0)
                         #:betar-2_t (betar-2 0.001 0.999 0.3)
                         #:density-2_t (density-2 #:exp 0.1 2000.0 10.0)

                         #:pitch-2_t (pitch-2 #:range #:exp 1.0 100.0 1.0 2.0)
                         #:pitch-H-2 (pitch-H-2 #:static 0.0 1.0 0.75)
                         #:pitch-warp-2 (pitch-warp-2 #:static -1.0 1.0 0.0)
                         #:pitch-speed-2_t (pitch-speed-2 #:exp 0.1 100.0 1.0)
                         #:pitch-range-2_t (pitch-range-2 #:exp 1.0 5.0 2.0)

                         #:azm-low-2_t (azm-low-2 #f)
                         #:azm-high-2_t (azm-high-2 #f)
                         #:azm-center-2_t (azm-center-2 -pi pi 0.0)
                         #:azm-range-2_t (azm-range-2 0 pi pi)
                         #:azm-speed-2_t (azm-speed-2 #:exp 0.01 40.0 1.0)
                         #:azm-H-2 (azm-H-2 #:static 0.0 1.0 0.75)
                         #:azm-warp-2 (azm-warp-2 #:static -1.0 1.0 0.2)
                         #:azm-circular-2? (azm-circular-2 #f)
                         
                         #:dist-speed-2_t (dist-speed-2 #:exp 0.1 100.0 1.0)
                         #:dist-2_t (dist-2 #:range #:exp 0.99 20.0 0.99 20)
                         #:dist-warp-2 (dist-warp-2 #:static -1.0 1.0 -0.1)
                         #:dist-H-2 (dist-H-2 #:static 0.0 1.0 0.75)
                         
                         #:pitch-start (pitch-start #:exp #:static 1.0 100.0 1.0)
                         #:pitch_t (pitch  #:range #:exp 1.0 100.0 1.0 2.0)
                         #:pitch-speed_t (pitch-speed #:exp 0.2 100.0 5.0)
                         ; #:pitch-range_t (pitch-range #:exp 1.0 5.0 2.0)
                         #:pitch-H (pitch-H #:static 0.0 1.0 0.75)
                         #:pitch-warp (pitch-warp #:static -1.0 1.0 0.0)
                         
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
                         #:dist-speed_t (dist-speed #:exp 0.1 100.0 1.0)
                         #:dist-H (dist-H #:static 0.0 1.0 0.75)
                         #:dist-warp (dist-warp #:static -1.0 1.0 0.2))

  (with-split-behavior ((pitch pitch-low pitch-high)
                        (dist dist-low dist-high)
                        (pitch-2 pitch2-low pitch2-high)
                        (dist-2 dist2-low dist2-high))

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
    (define model-1
      ;pdur f0 pitch p-range dist azm betar t
      (λ (pdur f0 pitch p-range dist azm betar t)
        #;(printf "rw-m3:model-1  ~a ~a ~a ~a ~a ~a ~a ~a~n"
                  pdur f0 pitch p-range dist azm betar loud)
        (rw-m2 #:dur pdur
               #:break_t break
               #:loud_t loud
               #:f0 f0
               #:pdur_t pdur-2
               #:model model-2
               #:density_t density-2
               #:betar_t betar-2
               
               #:pitch-start pitch
               #:pitch-range_t pitch-range-2
               #:pitch-H pitch-H-2
               #:pitch-warp pitch-warp-2
               #:pitch_t pitch-2
               #:pitch-speed_t pitch-speed-2

               #:azm-start azm
               #:azm-center_t azm-center-2
               #:azm-range_t azm-range-2              
               #:azm-speed_t azm-speed-2
               #:azm-low_t azm-low-2
               #:azm-high_t azm-high-2
               #:azm-circular? azm-circular-2
               #:azm-H azm-H-2

               #:dist-start dist
               #:dist_t dist-2
               #:dist-speed_t dist-speed-2
               #:dist-H dist-H-2
               #:dist-warp dist-warp-2
               )))
    
    (for/time (t gt dur (break))
      ([pdur (pdur t)]
       [pitch (pitch_t t)]
       ;[pitch-range (pitch-range t)]
       [pitch-range 2.0]
       [azm (azm_t t)]
       [dist (dist_t t)]
       ;[betar (betar t)]
       [betar 0.3])
      ;(printf "t: ~a pitch: ~a dist ~a  azm: ~a~n" t pitch dist azm )
      (model-1 pdur f0 pitch pitch-range dist azm betar t)
      (delay (ran:exp (/ (density t)))))))

(def-sound-model-proxy (rw-m3ap #:dur (dur +inf.0)
                                #:break_t break_t
                                #:pitch pitch
                                #:velocity (velocity 65))
  (rw-m3a #:dur dur
          #:f0 pitch
          #:break_t break_t))

#;(def-sound-model (rw-m3a #:dur (dur 5.0)
                         #:break_t (break (const #f))
                         ;#:loud_t (loud #:exp 0.0001 0.1 0.01)
                         #:loud_t (loud 0.01)
                         #:pdur_t (pdur #:exp 0.1 60.0 5.0)
                         #:density_t (density  #:exp 0.1 2000.0 2.0)
                         #:f0 (f0 440)
                         #:betar_t (betar 0.001 0.999 0.3)
                         
                         #:model-2 (model-2 
                                    (λ (pdur loud f0 pitch p-range dist azm betar t)
                                      #;(printf "rw-m3:model-2  ~a ~a ~a ~a ~a ~a ~a ~a ~a~n"
                                                pdur loud f0 pitch p-range dist azm betar t)
                                      (rm2a #:dur pdur
                                            #:loud loud
                                            #:dist dist
                                            #:azm azm
                                            #:beta betar
                                            #:pitch f0
                                            #:ratio pitch
                                            #:range 2
                                            #:n 5)))

                         #:pdur-2_t (pdur-2 #:exp 0.1 60.0 1.0)
                         #:betar-2_t (betar-2 0.001 0.999 0.3)
                         #:density-2_t (density-2 #:exp 0.1 2000.0 10.0)

                         #:pitch-2_t (pitch-2 #:range #:exp 1.0 100.0 1.0 2.0)
                         #:pitch-H-2 (pitch-H-2 #:static 0.0 1.0 0.75)
                         #:pitch-warp-2 (pitch-warp-2 #:static -1.0 1.0 0.0)
                         #:pitch-speed-2_t (pitch-speed-2 #:exp 0.1 100.0 1.0)
                         #:pitch-range-2_t (pitch-range-2 #:exp 1.0 5.0 2.0)

                         #:azm-low-2_t (azm-low-2 #f)
                         #:azm-high-2_t (azm-high-2 #f)
                         #:azm-center-2_t (azm-center-2 -pi pi 0.0)
                         #:azm-range-2_t (azm-range-2 0 pi pi)
                         #:azm-speed-2_t (azm-speed-2 #:exp 0.01 40.0 1.0)
                         #:azm-H-2 (azm-H-2 #:static 0.0 1.0 0.75)
                         #:azm-warp-2 (azm-warp-2 #:static -1.0 1.0 0.2)
                         #:azm-circular-2? (azm-circular-2 #f)
                         
                         #:dist-speed-2_t (dist-speed-2 #:exp 0.1 100.0 1.0)
                         #:dist-2_t (dist-2 #:range #:exp 0.99 20.0 0.99 20)
                         #:dist-warp-2 (dist-warp-2 #:static -1.0 1.0 -0.1)
                         #:dist-H-2 (dist-H-2 #:static 0.0 1.0 0.75)
                         #:model-1 (model-1
                                    ;pdur f0 pitch p-range dist azm betar t
                                    (λ (pdur f0 pitch p-range dist azm betar t)
                                      #;(printf "rw-m3:model-1  ~a ~a ~a ~a ~a ~a ~a ~a~n"
                                                pdur f0 pitch p-range dist azm betar loud)
                                      (rw-m2 #:dur pdur
                                             #:break_t break
                                             #:loud_t (const loud)
                                             #:f0 f0
                                             #:pdur_t pdur-2
                                             #:model model-2
                                             #:density_t density-2
                                             #:betar_t betar-2
                                             
                                             #:pitch-start pitch
                                             #:pitch-H pitch-H-2
                                             #:pitch-warp pitch-warp-2
                                             #:pitch_t pitch-2
                                             #:pitch-speed_t pitch-speed-2
                                             #:pitch-range_t pitch-range-2

                                             #:azm-start azm
                                             #:azm-H azm-H-2
                                             #:azm-speed_t azm-speed-2
                                             #:azm-low_t azm-low-2
                                             #:azm-high_t azm-high-2
                                             #:azm-center_t azm-center-2
                                             #:azm-range_t azm-range-2
                                             #:azm-circular? azm-circular-2

                                             #:dist-start dist
                                             #:dist-H dist-H-2
                                             #:dist-speed_t dist-speed-2
                                             #:dist-warp dist-warp-2
                                             #:dist_t dist-2)))

                         #:pitch-start (pitch-start #:exp #:static 1.0 100.0 1.0)
                         #:pitch_t (pitch  #:range #:exp 1.0 100.0 1.0 2.0)
                         #:pitch-speed_t (pitch-speed #:exp 0.2 100.0 5.0)
                         #:pitch-range_t (pitch-range #:exp 1.0 5.0 2.0)
                         #:pitch-H (pitch-H #:static 0.0 1.0 0.75)
                         #:pitch-warp (pitch-warp #:static -1.0 1.0 0.0)
                         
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
                         #:dist-speed_t (dist-speed #:exp 0.1 100.0 1.0)
                         #:dist-H (dist-H #:static 0.0 1.0 0.75)
                         #:dist-warp (dist-warp #:static -1.0 1.0 0.2))

  (with-split-behavior ((pitch pitch-low pitch-high)
                        (dist dist-low dist-high)
                        (pitch-2 pitch2-low pitch2-high)
                        (dist-2 dist2-low dist2-high))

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
    (for/time (t gt dur (break))
      ([pdur (pdur t)]
       [pitch (pitch_t t)]
       [pitch-range (pitch-range t)]
       [azm (azm_t t)]
       [dist (dist_t t)]
       [betar (betar t)])
      ;(printf "t: ~a pitch: ~a dist ~a  azm: ~a~n" t pitch dist azm )
      (model-1 pdur f0 pitch pitch-range dist azm betar t)
      (delay (ran:exp (/ (density t)))))))


;(rw-m3a)

#;(define (rw-m3b #:dur (dur 5.0)
                #:break_t (break (const #f))
                #:loud_t (loud_t (const (db -30)))
                #:pdur_t (pdur_t (const 40))
                #:density_t (density_t (const 5.0))
                #:f0 (f0 (const 440))
                #:betar_t (betar_t (const 0.3))
                
                #:model-2 (model-2 
                           (λ (pdur loud f0 pitch p-range dist azm betar t)
                             (printf "rw-m3:model-2  ~a ~a ~a ~a ~a ~a ~a ~a ~a~n"
                                     pdur loud f0 pitch p-range dist azm betar t)
                             (rm2a #:dur pdur
                                   #:loud loud
                                   #:dist dist
                                   #:azm azm
                                   #:beta betar
                                   #:pitch f0
                                   #:ratio pitch
                                   #:range 2
                                   #:n 5)))

                #:pdur-2_t (pdur-2_t (const 40))
                #:betar-2_t (betar-2_t (const 0.3))
                #:density-2_t (density-2_t (const 5.0))
                #:pitch-H-2 (pitch-H-2 0.5)
                #:pitch-warp-2 (pitch-warp-2 0.0)
                #:pitch-low-2_t (pitch-low-2 (const 1.0))
                #:pitch-high-2_t (pitch-high-2 (const 2.0))
                #:pitch-speed-2_t (pitch-speed-2 (const 1.0))
                #:pitch-range-2_t (pitch-range-2 (const 1.0))

                #:azm-H-2 (azm-H-2 0.5)
                #:azm-speed-2_t (azm-speed-2 (const 0.1))
                #:azm-low-2_t (azm-low-2 #f)
                #:azm-high-2_t (azm-high-2 #f)
                #:azm-center-2_t (azm-center-2 (const 0))
                #:azm-range-2_t (azm-range-2 (const pi))
                #:azm-circular-2? (azm-circular-2 #f)
                
                #:dist-H-2 (dist-H-2 0.5)
                #:dist-speed-2_t (dist-speed-2 (const 0.1))
                #:dist-warp-2 (dist-warp-2 -0.1)
                #:dist-low-2_t (dist-low-2 (const 1.0))
                #:dist-high-2_t (dist-high-2 (const 20.0))
                #:model-1 (model-1
                           ;pdur f0 pitch p-range dist azm betar t
                           (λ (pdur f0 pitch p-range dist azm betar t)
                             (printf "rw-m3:model-1  ~a ~a ~a ~a ~a ~a ~a ~a~n"
                                     pdur f0 pitch p-range dist azm betar t)
                             (rw-m2 #:dur pdur
                                    #:break_t break
                                    #:loud_t loud_t
                                    #:f0_t (const f0)
                                    #:pdur_t pdur-2_t
                                    #:model model-2
                                    #:density_t density-2_t
                                    #:betar_t betar-2_t
                                    
                                    #:pitch-start pitch
                                    #:pitch-H pitch-H-2
                                    #:pitch-warp pitch-warp-2
                                    #:pitch-low_t pitch-low-2
                                    #:pitch-high_t pitch-high-2
                                    #:pitch-speed_t pitch-speed-2
                                    #:p-range_t pitch-range-2

                                    #:azm-start azm
                                    #:azm-H azm-H-2
                                    #:azm-speed_t azm-speed-2
                                    #:azm-low_t azm-low-2
                                    #:azm-high_t azm-high-2
                                    #:azm-center_t azm-center-2
                                    #:azm-range_t azm-range-2
                                    #:azm-circular? azm-circular-2

                                    #:dist-start dist
                                    #:dist-H dist-H-2
                                    #:dist-speed_t dist-speed-2
                                    #:dist-warp dist-warp-2
                                    #:dist-low_t dist-low-2
                                    #:dist-high_t dist-high-2)))
                
                #:pitch-start (pitch-start 1.0)
                #:pitch-H (pitch-H 0.5)
                #:pitch-warp (pitch-warp 0.0)
                #:pitch-low_t (pitch-low (const 1.0))
                #:pitch-high_t (pitch-high (const 2.0))
                #:pitch-speed_t (pitch-speed (const 1.0))
                #:p-range_t (p-range_t (const 1.0))
                
                #:azm-start (azm-start 0.0)
                #:azm-H (azm-H 0.5)
                #:azm-speed_t (azm-speed (const 0.1))
                #:azm-low_t (azm-low #f)
                #:azm-high_t (azm-high #f)
                #:azm-center_t (azm-center (const 0))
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
  (for/time (t gt dur (break))
    ([f0 (f0 t)]
     [pdur (pdur t)]
     [pitch (pitch t)]
     [p-range (p-range t)]
     [azm (azm_t t)]
     [dist (dist_t t)]
     [betar (betar t)])
    ;(printf "t: ~a pitch: ~a dist ~a  azm: ~a~n" t pitch dist azm )
    (model-1 pdur f0 pitch p-range dist azm betar t)
    (delay (ran:exp (/ (density t))))))
