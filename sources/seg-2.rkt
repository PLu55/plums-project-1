#lang racket

;;; Beatstep triggered rectangular membranes

(provide (except-out
          (all-defined-out)
          scale-1
          rythm-1
          dir))

(require racket/random
         math/flonum
         plums/base
         plums/components/component
         plums/math
         plums/sound-model/repository/partials
         plums/sound-model/repository/impulse
         ;plums/gui/beatstep
         ;plums/wb/wb-beatstep
         plums/random
         ;plums/sound-models/iteration
         ;plums/wb/wb_random_walk_1
         ;math/flonum
         "../sound-models/rect-mem.rkt"
         "wb-rw-1.rkt"
         "../sound-models/rw.rkt"
         "../sound-models/rm.rkt"
         "../sound-models/plate.rkt"
         )

(component-start 'm2o)

(define (rythm-1->_t rythm)
  (λ (t)
    (quantize-discrete 
     (list->flvector rythm)
     (ran:log2 (first rythm) (last rythm)))))

(define (rythm-2->_t rythm)
  (define samp (samples-make rythm (map / rythm)))
  (λ (t) (samples-get samp)))

(define (ran-struct #:dur (dur 10.0)
                    #:break_t (break (const #f))
                    #:pdur_t (pdur (const 2.5))
                    #:density_t (density (const 2.0))
                    #:rythm (rythm (reverse (for/list ((i (in-range 1 6))) (/ 1.0 i))))
                    #:pitch_t (pitch (const 320.0))
                    #:loud_t (loudness (const (db -45)))
                    #:dist_t (dist (const 5.0))
                    #:azm_t (azm (const 0.0))
                    #:scale (scale (for/list ((i (in-range 12))) (cent (* 100 i))))
                    #:model (model 
                             (lambda (dur loud pitch dist azm t) 
                               (rm1 #:dur dur #:loud loud #:dist dist #:azm azm
                                    #:pitch pitch #:Lx 1 #:Ly 1))))
  (define scale_ (for/list ((s scale)) (cent->ratio s)))
  (define rythm_t (rythm-2->_t rythm))
  (for/time (t gt dur (break))
    ([rfreq (first (random-sample scale_ 1))]
     [loud (loudness t)]

     [freq (* (pitch t) rfreq)]
     [r  (rythm_t t)]
     [pdur (* (pdur t) r)]
     [dist (dist t)]
     [azm (azm t)])
    #;(printf "t: ~a r: ~a pdur: ~a loud: ~adB freq: ~a rfreq: ~a~n"
            t pdur r (rms->db loud) freq rfreq)
    (model pdur loud freq dist azm t) 
    (delay (/ pdur (density t)))))

(define (ran-struct-2 #:dur (dur 10.0)
                      #:break_t (break (const #f))
                      #:pdur_t (pdur (const 2.5))
                      #:tempo_t (tempo_t (const 60.0))
                      #:rythm (rythm (reverse (for/list ((i (in-range 1 6))) (/ 1.0 i))))
                      #:pitch_t (pitch (const 320.0))
                      #:loud_t (loudness (const (db -45)))
                      #:dist_t (dist (const 5.0))
                      #:azm_t (azm (const 0.0))
                      #:scale (scale (for/list ((i (in-range 12))) (cent (* 100 i))))
                      #:model (model 
                               (lambda (dur loud pitch dist azm t) 
                                 (rm1 #:dur dur #:loud loud #:dist dist #:azm azm
                                      #:pitch pitch #:Lx 1 #:Ly 1))))
  (define scale_ (for/list ((s scale)) (cent->ratio s)))
  (define rythm_t (rythm-2->_t rythm))
  (for/time (t gt dur (break))
    ([rfreq (first (random-sample scale_ 1))]
     [loud (loudness t)]
     [freq (* (pitch t) rfreq)]
     [r (rythm_t t)]
     [pdur (* (pdur t) r)]
     [dist (dist t)]
     [azm (azm t)])
    ;(printf "t: ~a r: ~a pdur: ~a loud: ~adB freq: ~a rfreq: ~a~n"
    ;          t r pdur(rms->db loud) freq rfreq)
    (model pdur loud freq dist azm t)
    ;(printf "delay ~a~n" (/ (* 60.0 pdur) (tempo_t t)))
    (delay (/ (* 60.0 r) (tempo_t t)))))

(begin
  (define scale-1 '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0))
  (define rythm-1 '(1/16 1/8 1/6 1/5 1/4 1/2 1))
  (define rythm-2 '(1/8 1/6 1/5 1/4 1/2 1))
  (define rythm-3 '(1/8 1/6 1/5 1/4 1/2))
  ;  (reverse (for/list ((i (in-range 1 16))) (/ 1.0 i)))
  (define dir 0.5))



(define (rs-1 #:dur (dur 5.0)
              #:loud_t (loud (const (db -25)))
              #:pdur_t (pdur (const 4.0))
              #:density_t (density (const 4.0))
              #:rythm (rythm rythm-1)
              #:pitch_t (pitch (const 55))
              #:scale (scale scale-1)
              #:ratio (ratio 1)
              #:diretion_t (direction (const 0.0))
              #:width_t (width (const 0.5))
              #:dist_t (dist (lambda (_) (ran:log2 1 40)))
              #:model (model (lambda (dur loud pitch dist azm t) 
                               (rm2a #:loud loud #:dur dur
                                     #:pitch pitch #:ratio ratio
                                     #:dist dist #:azm azm))))
  (define (azm_t t)
    (let ((w (width t)))
      (+ (direction t)(ran:uniform (- w) w))))  
  (ran-struct #:dur dur
              #:loud_t loud
              #:pitch_t pitch
              #:scale scale
              #:pdur_t pdur
              #:density_t density
              #:rythm rythm
              #:model model
              #:azm_t azm_t
              #:dist_t dist))

;;; the difference to rs-1 is that this returnes a procedure
(define (rs-2 #:dur (dur 5.0)
              #:loud_t (loud (const (db -25)))
              #:pdur_t (pdur (const 4.0))
              #:density_t (density (const 4.0))
              #:rythm (rythm rythm-1)
              #:pitch_t (pitch (const 55))
              #:scale (scale scale-1)
              #:ratio (ratio 1)
              #:diretion_t (direction (const 0.0))
              #:width_t (width (const 0.5))
              #:dist_t (dist (lambda (_) (ran:log2 1 40)))
              #:model (model (lambda (dur loud pitch dist azm t) 
                               (rm2a #:loud loud #:dur dur
                                     #:pitch pitch #:ratio ratio
                                     #:dist dist #:azm azm))))
  (λ  ()
    (define (azm_t t)
      (let ((w (width t)))
        (+ (direction t)(ran:uniform (- w) w))))  
    (ran-struct #:dur dur
                #:loud_t loud
                #:pitch_t pitch
                #:scale scale
                #:pdur_t pdur
                #:density_t density
                #:rythm rythm
                #:model model
                #:azm_t azm_t
                #:dist_t dist)))

;;; using tempo not density
(define (rs-3 #:dur (dur 5.0)
              #:loud_t (loud (const (db -25)))
              #:pdur_t (pdur (const 4.0))       ; normalized duration of a single note
                                                ; it's relative to the actual note value
              #:tempo_t (tempo_t (const 60.0))  ; tempo MM
              #:rythm (rythm rythm-1)           ; list of note values (as rational numbers)
              #:pitch_t (pitch (const 55))
              #:scale (scale scale-1)
              #:ratio (ratio 1)
              #:diretion_t (direction (const 0.0))
              #:width_t (width (const 0.5))
              #:dist_t (dist (lambda (_) (ran:log2 1 40)))
              #:model (model (lambda (dur loud pitch dist azm t) 
                               (rm2a #:loud loud #:dur dur
                                     #:pitch pitch #:ratio ratio
                                     #:dist dist #:azm azm))))
  (define (azm_t t)
    (let ((w (width t)))
      (+ (direction t)(ran:uniform (- w) w))))  
  (ran-struct-2 #:dur dur
              #:loud_t loud
              #:pitch_t pitch
              #:scale scale
              #:pdur_t pdur
              #:tempo_t tempo_t 
              #:rythm rythm
              #:model model
              #:azm_t azm_t
              #:dist_t dist))

#|
(plums-init #:except '(open-stage-control))

(require plums/wb/score/wb-notation)

(rs-3 #:dur 5.0
      #:pdur_t (const 4.0)
      #:tempo_t (const 60.0)
      #:rythm rythm-2
      #:model (lambda (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))
      
      #:loud_t (const (db -25)) 
      #:pitch_t (const 220)
      #:diretion_t (const (* 0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (lambda (_) (ran:log2 1 40))
      #:scale scale-1)

(rs-3 #:dur 5.0
      #:pdur_t (const 4.0)
      #:tempo_t (const 60.0)
      #:rythm rythm-2
      #:model (lambda (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))

      #:loud_t (const (db -25)) 
      #:pitch_t (const 220)
      #:diretion_t (const (* 0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (lambda (_) (ran:log2 1 40))
      #:scale scale-1)

(rs-3 #:dur 5.0
      #:pdur_t (const 4.0)
      #:tempo_t (const 60.0)
      #:rythm rythm-1
      #:model (λ (dur loud pitch dist azm t)
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1 #:dist dist #:azm azm))
      #:loud_t (const (db -25))
      #:pitch_t (const 220)
      #:diretion_t (const (* -0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (lambda (_) (ran:log2 1 40))
      #:scale scale-1)

(rs-3 #:dur 5.0
      #:pdur_t (const 4.0)
      #:tempo_t (const 60.0)
      #:rythm rythm-2
      #:model (lambda (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))
      #:loud_t (const (db -25)) 
      #:pitch_t (const 440)
      #:diretion_t (const (* -0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (lambda (_) (ran:log2 5 40))
      #:scale scale-1)

(rs-1 #:dur 5.0
      #:pdur_t (lambda (_) (ran:log2 1 8))
      #:rythm rythm-2
      #:model (λ (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))
      #:density_t (const 4.0)
      #:loud_t (const (db -25)) 
      #:pitch_t (const 220)
      #:diretion_t (const (* 0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (λ (_) (ran:log2 1 10))
      #:scale scale-1)

;;; from above, not equal as pdur is changing 
(rs-3 #:dur 5.0
      #:pdur_t (lambda (_) (ran:log2 1 8))
      #:tempo_t (const 60)
      #:rythm rythm-2
      #:model (λ (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))

      #:loud_t (const (db -25)) 
      #:pitch_t (const 220)
      #:diretion_t (const (* 0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (λ (_) (ran:log2 1 10))
      #:scale scale-1)

(rs-3 #:dur 5.0
      #:pdur_t (lambda (_) (ran:log2 2 8))
      #:tempo_t (const 60)
      #:rythm rythm-2
      #:model (lambda (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))

      #:loud_t (const (db -25)) 
      #:pitch_t (const 220)
      #:diretion_t (const (* 0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (const 0.0)
      #:scale scale-1)

(rs-3 #:dur 5.0
      #:pdur_t (lambda (_) (ran:log2 1 8))
      #:tempo_t (const 60)
      #:rythm rythm-1
      #:model (lambda (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))

      #:loud_t (const (db -25)) 
      #:pitch_t (const 220)
      #:diretion_t (const (* 0.0 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (const 0.0)
      #:scale scale-1)

(rs-3 #:dur 5.0
      #:pdur_t (lambda (_) (ran:log2 2 16))
      #:tempo_t (const 60)
      #:rythm rythm-1
      #:model (lambda (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                      #:dist dist #:azm azm))
      ;#:density_t (const 4.0)
      #:loud_t (const (db -25)) 
      #:pitch_t (const 110)
      #:diretion_t (const (* -0.5 pi))
      #:width_t (const (* 0.25 pi))
      #:dist_t (lambda (_) (ran:log2 1 10))
      #:scale scale-1)

(rs-1 #:dur 5.0
      #:pdur_t (const 4.0)
      #:rythm rythm-1
      #:model (lambda (dur loud pitch dist azm t) 
                (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 4
                      #:dist dist #:azm azm))
      #:density_t (const 4.0)
      #:loud_t (const (db -25)) 
      #:pitch_t (const 55)
      #:diretion_t (const (* -0.5 pi))
      #:width_t (const (* 0.35 pi))
      #:dist_t (lambda (_) (ran:log2 1 40))
      #:scale scale-1)


(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const (cent 791 55))
      #:scale scale-1
      #:ratio 1
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const (cent 791 110))
      #:scale scale-1
      #:ratio 1
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

;;; ***
(let ((dur 15.))
  (rs-1 #:dur dur
        #:loud_t (const (db -35))
        #:pdur_t (const 5.0)
        #:density_t (const 2.0)
        #:rythm rythm-1
        #:pitch_t (const (cent 791 55))
        #:scale scale-1
        #:ratio 1
        #:diretion_t (const (* 0.5 pi))
        #:dist_t (const 0.0)
        #:width_t (const (* 0.25 pi)))

  (rs-1 #:dur dur
        #:loud_t (const (db -35))
        #:pdur_t (const 5.0)
        #:density_t (const 2.0)
        #:rythm rythm-1
        #:pitch_t (const (cent 791 110))
        #:scale scale-1
        #:ratio 1
        #:diretion_t (const (* -0.5 pi))
        #:dist_t (const 0.0)
        #:width_t (const (* 0.25 pi)))
  )

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const (cent 0 110))
      #:scale scale-1
      #:ratio 1
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 110)
      #:scale scale-1
      #:ratio 2
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-3 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:tempo_t (const 60.0)
      #:rythm rythm-1
      #:pitch_t (const 110)
      #:scale scale-1
      #:ratio 4
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-3 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 1.0)
      #:tempo_t (const 60.0)
      #:rythm rythm-1
      #:pitch_t (const 110)
      #:scale scale-1
      #:ratio 4
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 220)
      #:scale scale-1
      #:ratio 1
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-3 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 5.0)
      #:tempo_t (const 36.0)
      #:rythm rythm-1
      #:pitch_t (const 220)
      #:scale scale-1
      #:ratio 1
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-3 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:tempo_t (const 60.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 8
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 8
      #:diretion_t (const 0.75)
      #:dist_t (const 5.0)
      #:width_t (const 6.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 16
      #:diretion_t (const 0.)
      #:width_t (const (* 2 pi)))

(rs-1 #:dur 5.0
      #:loud_t (const (db -30))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 8
      #:diretion_t (const 0.75)
      #:dist_t (const 5.0)
      #:width_t (const 6.29))

(rs-1 #:dur 5.0
      #:loud_t (const (db -30))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 4
      #:diretion_t (const (* pi -0.5))
      #:width_t (const 0.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -30))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 8
      #:diretion_t (const -0.75)
      #:width_t (const 0.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -30))
      #:pdur_t (const 2.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 4
      #:diretion_t (const (- pi))
      #:width_t (const 0.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 440)
      #:scale scale-1
      #:ratio 1
      #:diretion_t (const (* pi 0.75))
      #:width_t (const  (* 0.25 pi)))

(begin
(rs-1 #:dur 15.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 220)
      #:scale scale-1
      #:ratio 1
      #:diretion_t (const (* pi -0.25))
      #:width_t (const  (* 0.25 pi)))

(rs-1 #:dur 15.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 220)
      #:scale scale-1
      #:ratio 2
      #:diretion_t (const (* 0.25 pi))
      #:width_t (const (* 0.25 pi)))

(rs-1 #:dur 15.0
      #:loud_t (const (db -30))
      #:pdur_t (const 6.0)
      #:density_t (const 2.0)
      #:rythm rythm-1
      #:pitch_t (const 55)
      #:scale scale-1
      #:ratio 4
      #:diretion_t (const (- pi))
      #:width_t (const (* 0.5 pi)))
)

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 220)
      #:scale scale-1
      #:ratio 3
      #:diretion_t (const -.75)
      #:width_t (const 0.25))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const 220)
      #:scale scale-1
      #:ratio 3
      #:diretion_t (const -.75)
      #:dist_t (const 0.0)
      #:width_t (const 0.25))

(for/list ((s scale-1)) (cent->ratio s))
(ran:uniform -0.5 0.5)
(ran:log2 1 20) 
(reverse '(1 1/2 1/4 1/8 1/16 1/32))

(rs-1 #:dur 5.0
      #:loud_t (const (db -35))
      #:pdur_t (const 3.0)
      #:density_t (const 3.0)
      #:rythm rythm-1
      #:pitch_t (const (cent 791 110))
      #:scale '(0.0)
      #:ratio 1
      #:diretion_t (const 0.75)
      #:dist_t (const 0.0)
      #:width_t (const 6.25))

#;(define (plate-1 #:dur (dur 30) 
                 #:loud (loud (db -30)) 
                 #:pitch (pitch 550.0)
                 #:n (n 60)   ; partials in plate in each dimension
                 #:nx (nx #f) ; partials in plate in the x dimension
                 #:ny (ny #f) ; partials in plate in the y dimension
                 #:xy (xy 1)  ; ratio between the x and y dimension
                 #:m (m 20)   ; sieve, max number of parials per octave
                 #:slope (slope -4)
                 #:dslope (dslope -4)
                 #:azm (azm 0.0)
                 #:dist (dist 10.0)))

(ran-struct #:dur 15.0
       #:pdur_t (const 4.0)
       #:rythm '(1/11 1/9 1/8 1/7 1/5 2)
       #:density_t (const 4.0)
       #:loud_t (const (db -30)) 
       #:pitch_t (const (cent 791 110))
       #:azm_t (lambda (_) (+ (* -0.5 pi) (ran:uniform (* -0.35 pi)(* 0.35 pi))))
       #:dist_t (lambda (_) (ran:log2 1 40))
       #:scale '(0.0)
       #:model (lambda (dur loud pitch dist azm t) 
                 (plate-1 #:dur dur #:loud loud #:dist dist #:azm azm
                          #:pitch pitch #:xy 2)))

(ran-struct #:dur 5.0
       #:pdur_t (const 8.0)
       #:rythm '(1/11 1/8 1/7 1/6 1/5 2)
       #:density_t (const 8.0)
       #:loud_t (const (db -30)) 
       #:pitch_t (const (cent 0 110))
       #:azm_t (lambda (_) (+ (* 0.5 pi) (ran:uniform (* -0.35 pi)(* 0.35 pi))))
       #:dist_t (lambda (_) (ran:log2 1 40))
       #:scale '(0.0)
       #:model (lambda (dur loud pitch dist azm t) 
                 (plate-1 #:dur dur #:loud loud #:dist dist #:azm azm
                          #:pitch pitch #:xy 2)))

;****
(ran-struct #:dur 15.0
       #:pdur_t (const 16.0)
       #:rythm '(1/11 1/8 1/7 1/6 1/5 2)
       #:density_t (const 8.0)
       #:loud_t (const (db -30)) 
       #:pitch_t (const (cent 0 55))
       #:azm_t (lambda (_) (+ (* 0.5 pi) (ran:uniform (* -0.35 pi)(* 0.35 pi))))
       #:dist_t (lambda (_) (ran:log2 1 40))
       #:scale '(0.0)
       #:model (lambda (dur loud pitch dist azm t) 
                 (plate-1 #:dur dur #:loud loud #:dist dist #:azm azm
       #:pitch pitch #:xy 2)))

;;; try to make it equal to ran-struct above. What's the difference???
;;; the difference is the #:scale
(rs-3  #:dur 15.0
       #:pdur_t (const 16.0)
       #:rythm '(1/11 1/8 1/7 1/6 1/5 2)
       #:tempo_t (const 30.0)
       #:loud_t (const (db -30)) 
       #:pitch_t (const (cent 0 55))
       #:scale '(0.0) 
       #:diretion_t (const 0.5)
       #:width_t (const 0.7)
       #:dist_t (lambda (_) (ran:log2 1 40))
       #:model (lambda (dur loud pitch dist azm t) 
                 (plate-1 #:dur dur #:loud loud #:dist dist #:azm azm
       #:pitch pitch
       #:xy 2)))

(ran-struct #:dur 5.0
       #:pdur_t (const 4.0)
       #:rythm '(1/11 1/9 1/8 1/7 1/5 2)
       #:density_t (const 4.0)
       #:loud_t (const (db -35)) 
       #:pitch_t (const (cent 791 220))
       #:azm_t (lambda (_) (+ (* -0.5 pi) (ran:uniform (* -0.35 pi)(* 0.35 pi))))
       #:dist_t (lambda (_) (ran:log2 1 40))
       #:scale '(0.0)
       #:model (lambda (dur loud pitch dist azm t) 
                 (plate-1 #:dur dur #:loud loud #:dist dist #:azm azm
                          #:slope -6 #:dslope -6
                          #:pitch pitch #:xy 2)))

(ran-struct #:dur 5.0
       #:pdur_t (const 4.0)
       #:rythm '(1/11 1/9 1/8 1/7 1/5 2)
       #:density_t (const 4.0)
       #:loud_t (const (db -35)) 
       #:pitch_t (const (cent 791 440))
       #:azm_t (lambda (_) (+ (* -0.5 pi) (ran:uniform (* -0.35 pi)(* 0.35 pi))))
       #:dist_t (lambda (_) (ran:log2 1 40))
       #:scale '(0.0)
       #:model (lambda (dur loud pitch dist azm t) 
                 (plate-1 #:dur dur #:loud loud #:dist dist #:azm azm
                          #:slope -6 #:dslope -6
                          #:pitch pitch #:xy 2)))

;;;............................................................. ran-struct-2 ...

(define (select-duration rythm)
  (quantize-discrete 
   (list->flvector rythm)
   (ran:log2 (first rythm)(last rythm))))

(select-duration rythm-1)

(define tempo (make-parameter '( 1/4 . 60)))

(define (note-value->duration tn)
  (define tpo  (tempo))
  (* tn (cdr tpo) 1/60 (/ (car tpo))))

(note-value->duration 1/4)



(define (ran-struct-2 #:dur (dur 10.0)
                      #:break_t (break (const #f))
                      #:pdur_t (pdur (const 2.5))
                      #:density_t (density (const 2.0))
                      #:rythm (rythm
                               (reverse (for/list ((i (in-range 1 6))) (/ 1.0 i))))
                      #:pitch_t (pitch (const 320.0))
                      #:loud_t (loudness (const (db -45)))
                      #:dist_t (dist (const 5.0))
                      #:azm_t (azm (const 0.0))
                      #:scale (scale (for/list ((i (in-range 12))) (cent (* 100 i))))
                      #:model (model 
                               (lambda (dur loud pitch dist azm t) 
                                 (rm1 #:dur dur #:loud loud #:dist dist #:azm azm
                                      #:pitch pitch #:Lx 1 #:Ly 1))))
  (define scale_ (for/list ((s scale)) (cent->ratio s)))
  (for/time (t gt dur (break))
    ([rfreq (first (random-sample scale_ 1))]
     [loud (loudness t)]
     [freq (* (pitch t) rfreq)]
     [r  (quantize-discrete 
          (list->flvector rythm)
          (ran:log2 (first rythm) (last rythm)))]
     [pdur (* (pdur t) r)]
     [dist (dist t)]
     [azm (azm t)])
    #;(printf "t: ~a r: ~a pdur: ~a loud: ~adB freq: ~a rfreq: ~a~n"
              t pdur r (rms->db loud) freq rfreq)
    (model pdur loud freq dist azm t) 
    (delay (/ pdur (density t)))))


(define a (ran:select_t rythm-1 (map / rythm-1)))

(require plums/statistics/histogram)

(plot-histogram
  (histogram 
    (for/list ((i (in-range 10000)))
      (a 0.0))))


(define (select-duration_t rythm)
  (λ (_) (select-duration rythm)))

(define b (select-duration_t rythm-1))

(plot-histogram
(histogram 
 (for/list ((i (in-range 1000)))
  (b 0.0))))

(map log2 rythm-1)

(define (histo seq n dx)
   (define bin-edges (for/flvector ((x (in-range 0.0 (* n dx) dx))) x))
   (define bins (make-vector n 0))
   (
)



(define data
'(0.34022579929481495
  0.4079652903765536
  0.1375812732250847
  0.1721832022029257
  0.12602741823662142
  0.2527265235989744
  0.08964607361584699
  0.24458124346876298
  0.11072252393964399
  0.7405968210473016
  0.3110860419032941
  0.1515001692197032
  0.4498970194968306
  0.27158053759523176
  0.167640105772613
  0.4969057530408757
  0.10545198546376498
  0.6749310965150742
  0.24772581559345366
  0.2494163642943572
  0.14286791855296205
  0.19848803390853517
  0.09852540127766984
  0.517346871646593
  0.68907607008547
  0.1396543598445456
  0.1560850854224514
  0.23222704431733224
  0.0977664294901971
  0.4917586810406416
  0.08320895510560358
  0.08369104531528022
  0.11173833922732383
  0.11195882112058748
  0.20650227854749978
  0.06434239897835686
  0.22427572466193801
  0.08747014801317753
  0.4605644159228207
  0.09730664004514496
  0.1193109094526808
  0.2838883932396087
  0.22849084141165582
  0.280257375167806
  0.7549974630975524
  0.8214399426773935
  0.7552213780006858
  0.4057137156274983
  0.4567729490107363
  0.40006780927780344
  0.3274121261854399
  0.9829463840370316
  0.07189868732346587
  0.2863192440631956
  0.9508993167044434
  0.15277609572731252
  0.14356576993363956
  0.828610916235917
  0.33694856435849824
  0.14426574455620444
  0.9475302871529977
  0.11968040466981941
  0.37078568215759844
  0.45163153610530316
  0.07088861454606166
  0.33366229397036906
  0.39350861922245123
  0.08701827904411798
  0.11373263156553375
  0.681157392398367
  0.20126317258370988
  0.5658025789154199
  0.9113650779089135
  0.39777757062498476
  0.18320523238066977
  0.21642909603415197
  0.21947780167318767
  0.06831862555164993
  0.37401435004022776
  0.3098190178170603
  0.0816231567594274
  0.6849451638146522
  0.2523268040819384
  0.6991927381229371
  0.4081912552532867
  0.3911830589175933
  0.2406493877494124
  0.290009230621027
  0.13357508412100808
  0.15496634241428217
  0.33518698561071053
  0.10292202240516521
  0.10135388763834591
  0.3134337930169036
  0.13384596117759048
  0.0713525538467107
  0.3940150903480695
  0.08672965954186053
  0.5290059663483272
  0.5984188018815264))


(plot-histogram (histogram  (for/list ((i (in-range 10000))) (b 0.0))))
	
(define (event-sequence-run es (tadj -1.05e-3))
  (process
   (let ((t0 (maestro-time)))
     (event-sequence-foldl
      (lambda (e te)
        (let* ((t (- (maestro-time) t0))
               (dt (- (event-time e) t)))
          
          (if (< dt 1.0e-3)
              (begin
                ((event-what e))
                ;(printf "no wait rt: ~a et: ~a  t: ~a te: ~a dt: ~a~n" (- (maestro-time) t0) (event-time e) t te  dt)
                (+ te (- (event-time e) (- (maestro-time) t0))))
              (begin
                (delay/abs (+ t dt t0 tadj))
                ((event-what e))
                ;(printf "wait rt: ~a et: ~a  diff: ~a t: ~a te: ~a dt: ~a~n" (- (maestro-time) t0) (event-time e) (- (event-time e) (- (maestro-time) t0)) t te  dt)
                (+ te (- (event-time e) (- (maestro-time) t0)))))))
      0.0
      es))))



 (rythm-2->_t rythm-1)
((rythm-2->_t rythm-1) 0.0)



(define (rs-1->rs-3 s-exp)
  (define pdur #f)
  (define density #f)
  (let loop ((e (cdr s-exp))
             (r '(rs-3) ))
    (cond ((null? e)
           (unless (and (number? pdur)
                        (number? density))
             (error 'rs-1->rs-3 "unexpected pdur: ~a or/and density: ~a"
                    pdur density))
           (reverse r))
          ((and (eq? (car e) '#:density_t)
               (list? (cadr e))
               (eq? (caadr e) 'const))
           (set! density (cadadr e))
           (if (number? pdur)
               (loop (cddr e) (list* `(const ,(* 60. density (/ pdur))) '#:tempo_t r))
               (loop (cddr e) r)))
          ((and (eq? (car e) '#:pdur_t)
               (list? (cadr e))
               (eq? (caadr e) 'const))
           (set! pdur (cadadr e))
           (if (number? density)
               (loop (cddr e) (list* `(const ,(* 60. density (/ pdur))) '#:tempo_t
                                     `(const ,pdur) '#:pdur_t r))
               (loop (cddr e) (list* `(const ,pdur) '#:pdur_t r))))
          (else
           (loop (cddr e) (list* (cadr e)(car e) r))))))




|#
