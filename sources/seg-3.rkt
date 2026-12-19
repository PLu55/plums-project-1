#lang racket/base

;;; Experiment with keypad triggered processes with off/break functioinality

(provide (all-defined-out))

(require (for-syntax racket/base)
         racket/random
         plums/base
         plums/math
         plums/timeline
         plums/sound-model/repository/partials
         plums/sound-model/repository/impulse
         plums/device/beatstep
         plums/device/vi49
         plums/random/random
         "seg-1.rkt"
         "wb-rw-1.rkt"
         "../sound-models/rect-mem.rkt"
         "../sound-models/rm.rkt"
         "../sound-models/rw.rkt"
         "../sound-models/rw-m.rkt"
         "../sound-models/plate.rkt"
         "../sound-models/bell.rkt"
         )

(define (scale-step n scale fref)
  (cent (list-ref scale n) fref))

(define (ran-struct #:dur (dur 10.0)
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

(begin
  (define scale-1 '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0))
  (define rythm-1 '(1/16 1/8 1/6 1/5 1/4 1/2 1))
  (define rythm-2 '(1/8 1/6 1/5 1/4 1/2 1))
  (define rythm-3 '(1/8 1/7 1/6 1/5 1/4 1/2 1))
  ;  (reverse (for/list ((i (in-range 1 16))) (/ 1.0 i)))
  (define dir 0.5))

(define (rs-1 #:dur (dur 5.0)
             #:break_t (break (const #f))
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
              #:break_t break
              #:loud_t loud
              #:pitch_t pitch
              #:scale scale
              #:pdur_t pdur
              #:density_t density
              #:rythm rythm
              #:model model
              #:azm_t azm_t
              #:dist_t dist))

; TODO: fix this!
#;(begin
  (define k0 1) ; fix, this should be 36 
  (define device vi49)
  (define vrange 80)
  (let ((break #f))
    (send device key-action-set! k0
          (lambda (type n vel)
            (define w (* 0.2 pi))
            (cond ((eq? type 'note-off)
                   (set! break #t))
                  ((eq? type 'note-on)
                   (set! break #f)
                   (rs-1 #:dur 5.0
                         #:break_t (λ () break)
                         #:pdur_t (const 4.0)
                         #:rythm rythm-3
                         #:model (lambda (dur loud pitch dist azm t) 
                                   (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                                         #:dist dist #:azm azm))
                         #:density_t (const 4.0)
                         #:loud_t (const (db -25)) 
                         #:pitch_t (const 220)
                         #:diretion_t (const (* 0.5 pi))
                         #:width_t (const (* 0.35 pi))
                         #:dist_t (lambda (_) (ran:log2 1 40))
                         #:scale scale-1)))))))

(define (fumm #:dist-1 (dist-1 1.0) #:dist-2 (dist-2 40)
              #:dir (dir (* pi 0.5)) #:width (width (* pi 0.35)))
  (rs-1 #:dur 5.0
        #:pdur_t (const 4.0)
        #:rythm rythm-1
        #:model (lambda (dur loud pitch dist azm t) 
                  (rm2a #:loud loud #:dur dur #:pitch pitch #:ratio 1
                        #:dist dist #:azm azm))
        #:density_t (const 4.0)
        #:loud_t (const (db -25)) 
        #:pitch_t (const 220)
        #:diretion_t (const dir)
        #:width_t (const width)
        #:dist_t (lambda (_) (ran:log2 dist-1 dist-2))
        #:scale scale-1))
#|

(fumm #:dir (* pi 0.5) #:width 0.25)
(fumm #:dist-2 20 #:dir (* pi -0.5) #:width 0.25)
(fumm #:dist-1 10.0  #:dir 0.0 #:width 0.25)

(define-syntax (when-note-on stx)
    (syntax-case stx ()
      [(_ what)
       #'(lambda (t n v)
           (when (eq? t 'note-on)
             what))]))

(define-syntax (on-beatstep-pad stx)
    (syntax-case stx ()
      [(_ n what)
       #'(send beatstep key-action-set!
          n
          (when-note-on what))]))

(define (dist v (range 60))
  (if (= v 1.0) 0.0 (interp/exp (- 1.0 v) 1 range)))

(define (ran:pos d w)
  (+ (* d pi)(ran:uniform (- w) w)))

(begin
  (define k0 1) ; fix, this should be 36 
  (define device vi49)
  (define vrange 80)
  
  (send device key-action-set! k0
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 1
             #:loud (db -25)
             #:pitch (cent 0 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (send device key-action-set! (+ k0 1)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 1
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (send device key-action-set! (+ k0 2)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 3
             #:loud (db -25)
             #:pitch (cent 0 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (send device key-action-set! (+ k0 3)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 3
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (send device key-action-set! (+ k0 4)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 8
             #:loud (db -25)
             #:pitch (cent 0 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm (ran:pos 0.5 w)))))

  (send device key-action-set! (+ k0 5)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 8
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (send device key-action-set! (+ k0 6)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 8
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:gliss 1.0 
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (send device key-action-set! (+ k0 13)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 0.5
             #:loud (db -25)
             #:pitch (cent 0 440.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (send device key-action-set! (+ k0 15)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 0.05
             #:loud (db -25)
             #:pitch (cent 0 880.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (send device key-action-set! (+ k0 15)
        (lambda (type n vel) 
          (define w (* 0.2 pi))
          (when (eq? type 'note-on)
            (plate-1
             #:dur 0.05
             #:loud (db -25)
             #:pitch (cent 0 880.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))
  )

(on-beatstep-pad 
 9
 (plate-1))

(on-beatstep-pad 
 4
 (plate-1 #:pitch  (cent 0 110.0)
          #:dist 1.0))

(on-beatstep-pad 
 12
 (plate-1 #:dur 2
          #:loud (db -25)
          #:pitch  (cent 0 110.0)
          #:dist 1.0))

(on-beatstep-pad 
 13
 (plate-1 #:dur 2
          #:pitch  (cent 791 110.0)
          #:dist 5.0
          #:azm (* 0.2 pi)))

(on-beatstep-pad 
 14
 (plate-1 #:dur 2
          #:pitch  (cent 791 110.0)
          #:dist 5.0
          #:azm (* -0.2 pi)))

(on-beatstep-pad 
 3
 (plate-1 #:pitch  (cent 0 110.0)
          #:dist 2.0))

(on-beatstep-pad 
 11
 (plate-1 #:dur 5
          #:pitch  (cent 0 110.0)
          #:dist 5.0))

(on-beatstep-pad 
 2
 (plate-1 #:pitch  (cent 0 110.0)
          #:dist 5.0))

(on-beatstep-pad 
 9
 (plate-1 #:pitch  (cent 791 55.0)
          #:dist 5.0))

(on-beatstep-pad 
 5
 (plate-1 #:pitch  (cent 791 110.0)
          #:dist 5.0))

(on-beatstep-pad 
 6
 (plate-1 #:pitch  (cent 0 220.0)
          #:dist 5.0))

(on-beatstep-pad 
 7
 (plate-1 #:pitch  (cent 0 440.0)
          #:dist 5.0))


(on-beatstep-pad 
 1
 (plate-1 #:pitch  (cent 0 55.0)
          #:dist 5.0))

(on-beatstep-pad 
 0
 (plate-1 #:dur 90
          #:loud (db -20)
          #:pitch  (cent 0 27.5)
          #:slope -3
          #:n 100
          #:m 30
          #:dist 5.0))

(on-beatstep-pad 
 8
 (plate-1 #:dur 90
          #:loud (db -40)
          #:pitch  (cent 0 27.5)
          #:slope -6
          #:n 100
          #:m 30
          #:dist 5.0
          #:azm (* 0.8 pi)))

;;;------------------------------------------------------------------------------
;;; Korta slag med plate-1 följt av kort rw-m2-t utan efterklang.
;;; Lång och stor efterklang > 6s 


;;;------------------------------------------------------------------------------
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (cent 791 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55) #:beta 4.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55) #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -30) #:dur 20.0 #:f0 (cent 791 55) #:p-high 16 #:beta 4.0
        #:density 2.0)




(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 0 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 1 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 2 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 3 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 4 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 5 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 6 scale-1 55) #:beta 8.0 #:density 1.0)

(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 0 scale-1 110) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 1 scale-1 110) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 2 scale-1 110) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 3 scale-1 110) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 4 scale-1 110) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 5 scale-1 110) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (scale-step 6 scale-1 110) #:beta 8.0 #:density 1.0)

(rw-m2a #:loud (db -45) #:dur 20.0 #:f0 (cent 0 55) #:beta 8.0 #:density 1.0)

(bell1 #:dur1 30.0 
       #:dur2 30.0
       #:loud (db -40)
       #:loud_part (db -15)
       #:pitch (cent 0 440.0)
       #:slope -8.0
       #:dist 5.0)

(bell1 #:dur1 40.0 
       #:dur2 30.0 
       #:loud (db -25)
       #:loud_part (db -10)
       #:pitch (cent 0 55.0)
       #:dist 10.0)

(bell1 #:dur1 0.0 
       #:dur2 30.0 
       #:loud (db -25)
       #:loud_part (db -10)
       #:pitch (cent 0 55.0)
       #:dist 10.0)

(define (foo)
  (bell1 #:dur1 30 
         #:dur2 0 
         #:loud (db -30)
         #:loud_part (db -15)
         #:pitch (cent 0 55.0)
         #:dist 10.0))

(rw-m2a #:loud (db -46) #:dur 20.0 #:f0 (scale-step 1 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -46) #:dur 20.0 #:f0 (scale-step 4 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -46) #:dur 20.0 #:f0 (scale-step 6 scale-1 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -46) #:dur 20.0 #:f0 (scale-step 6 scale-1 55) #:beta 2.0 #:density 1.0)

(beatstep-pad-handler-set! 
 8
 (lambda (t n v)
   (when (eq? t 'note-on)
     (rw-m2a #:loud (db -30) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 16 
             #:beta 6 
             #:density 2.0
             #:dist 10.0))))


(define (shh dur p-dur beta pitch dist dens p-high)
  (lambda (t n v)
     (when (eq? t 'note-on)
       (rw-m2a #:loud (db -30) 
               #:dur dur
               #:pdur p-dur
               #:f0 pitch 
               #:p-high p-high 
               #:beta beta 
               #:density dens
               #:dist dist))))

(begin
  (define n 8)
  (define (incr) (begin0 n (set! n (add1 n))))
  (beatstep-pad-handler-set! (incr) (shh 15 40 8 55 5 2 4))
  (beatstep-pad-handler-set! (incr) (shh 15 40 8 110 5 2 4))
  (beatstep-pad-handler-set! (incr) (shh 15 40 6 110 5 2 8))
  (beatstep-pad-handler-set! (incr) (shh 15 40 6 110 5 2 16))
  (beatstep-pad-handler-set! (incr) (shh 15 40 6 110 5 2 32)))
  
(begin 
  (beatstep-pad-handler-set! 
   8
   (lambda (t n v)
     (rw-m2a #:loud (db -30) 
             #:dur 20
             #:pdur 60
             #:f0 (cent 0 110) 
             #:p-high 32 
             #:beta 8 
             #:density 2.0
             #:dist 5.0)))

  (beatstep-pad-handler-set! 
   9
   (lambda (t n v)
     (rw-m2a #:loud (db -40) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 4  
             #:beta 8 
             #:density 2.0
             #:azm 0
             #:dist 20.0)))

  (beatstep-pad-handler-set! 
   10
   (lambda (t n v)
     (rw-m2a #:loud (db -30) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 8 
             #:beta 6 
             #:density 2.0
             #:dist 10.0)))

  (beatstep-pad-handler-set! 
   11
   (lambda (t n v)
     (rw-m2a #:loud (db -30) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 16 
             #:beta 6 
             #:density 2.0
             #:dist 10.0)))

  (beatstep-pad-handler-set! 
   11
   (lambda (t n v)
     (rw-m2a #:loud (db -30) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 16 
             #:beta 6 
             #:density 2.0
             #:dist 10.0))))



(define (foo n scale)
  (for ((pitch scale)
        (i (in-naturals n)))
    (beatstep-pad-handler-set!
     i
     (lambda (t n v)
       (when (eq? t 'note-on)
         (printf "v: ~a~n" v)
       (bell3 #:dur 5.0
              #:loud (db (+ (* 40 v) -65))
              #:n 15
              #:pitch pitch
              #:slope (+ (* 18 v) -19)
              #:dslope -12
              #:dist 1.0))))))

(define scale-1 '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0))
(define scale-2 '(0.0 220.0 407.0 603.0 791.0 919.0 1109.0))

(foo 0 (for/list ((s scale-2)) (cent s 110)))
(foo 8 (for/list ((s scale-2)) (cent s 220)))


(define (fuu x)
  (+ (* 15 x) -45))

(fuu 1)

(define (bell3 #:dur (dur 20) 
               #:loud (loud (db -30)) 
               #:pitch (pitch 220.0)
               #:beta (beta 0.001)
               #:slope (slope -4)
               #:dslope (dslope -4)
               #:azm (azm 0.0)
               #:dist (dist 10.0)
               #:n (n 20)
               #:m (m 60))
  (define p1 (rectangular-membrane-partials #:np m #:nq m #:Lx 1 #:Ly 1))
    (imp1 #:dur dur #:loud loud #:pitch pitch
          #:beta beta
          #:part (partial-sieve p1 pitch n)
          #:slope slope
          #:dslope dslope 
          #:gliss 0.0
          #:azm azm
          #:dist dist))
                           
 (rw-m2a #:loud (db -45) 
                 #:dur 20.0
                 #:f0 (cent 0 110.0) 
                 #:p-high 4.0
                 #:beta 4.0              
                 #:density 2.0
                 #:dist 5.0)

(rw-m2a #:loud (db -45) 
                 #:dur 20.0
                 #:f0 (cent 0 110.0) 
                 #:p-high 8.0
                 #:beta 4.0          
                 #:density 2.0
                 #:dist 5.0)



(rw-m2a #:loud (db -45) 
                 #:dur 20.0
                 #:f0 (cent 0 220.0) 
                 #:p-high 4.0
                 #:beta 4.0              
                 #:density 2.0
                 #:dist 5.0)

(rw-m2a #:loud (db -45) 
                 #:dur 20.0
                 #:f0 (cent 0 220.0) 
                 #:p-high 4.0
                 #:beta 2.0              
                 #:density 2.0
                 #:dist 2.0)

;;; mycket reverb
(tl-run
 (par
  (leaf* 20
        (bell1 #:dur1 30.0
               #:dur2 0.0 
               #:loud (db -30)
               #:loud_part (db -25)
               #:pitch  (cent 0 220.0)
               #:dist 10.0))
  (leaf* 20
        (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 220.0) 
                 #:p-high 4.0
                 #:beta 4.0              
                 #:density 2.0
                 #:dist 10.0))))

(define (pjong #:pitch (pitch (cent 0 220)))
  (tl-run
   (par
    (leaf* 20
          (bell1 #:dur1 30.0 
                 #:dur2 0.0 
                 #:loud (db -30)
                 #:loud_part (db -25)
                 #:pitch pitch
                 #:dist 10.0))
  (leaf* 20
        (rw-m2a #:loud (db -55) 
                 #:dur 20.0 
                 #:f0 pitch
                 #:p-high 4
                 #:beta 8.0              
                 #:density 2.0
                 #:dist 10.0)))))

(pjong #:pitch (cent 0 110.))
(pjong #:pitch (cent 0 220.))
(pjong #:pitch (cent 791 220.))
(pjong #:pitch (cent 0 440.))

(define (thong #:pitch (pitch (cent 0 220))
               #:dist (dist 10.0)
               #:p-high (p-high 4)
               #:beta (beta 8.0))
  (tl-run
   (par
    (leaf* 20
          (bell1 #:dur1 30.0
                 #:dur2 0.0 
                 #:loud (db -30)
                 #:loud_part (db -25)
                 #:pitch pitch
                 #:dist dist))
    (leaf* 20
          (rw-m2a #:loud (db -50) 
                  #:dur 20.0
                  #:f0 pitch 
                  #:p-high p-high
                  #:beta beta              
                  #:density 2.0
                  #:dist dist)))))

(thong #:pitch (cent 791 220.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 0 220.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 791 110.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 0 110.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 791 55.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 0 55.) #:dist 10.0 #:p-high 4 #:beta 8.0)

(thong #:pitch (cent 791 220) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 0 220) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 791 110) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 0 110) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 791 55) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 0 55) #:dist 5.0 #:p-high 8 #:beta 8.0)


(thong #:pitch (cent 0 110) #:dist 2.0 #:p-high 16 #:beta 4.0)
(thong #:pitch (cent 0 110) #:dist 1.0 #:p-high 32 #:beta 8.0)
(thong #:pitch (cent 791 220) #:dist 1.0 #:p-high 16 #:beta 8.0)

(tl-run
 (par
  (leaf* 20
        (bell1 #:dur1 30.0
               #:dur2 0.0 
               #:loud (db -30)
               #:loud_part (db -25)
               #:pitch  (cent 0 110.0)
               #:dist 5.0))
  (leaf* 20
        (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 110.) 
                 #:p-high 8.0
                 #:beta 8.0              
                 #:density 2.0
                 #:dist 5.0))))

(tl-run
 (seq
  (leaf* 25
        (bell1 #:dur1 30.
               #:dur2 0.0 
               #:loud (db -30)
               #:loud_part (db -25)
               #:pitch  (cent 0 220.0)
               #:dist 10.0))
  (par
   (leaf* 25 
         (bell1 #:dur1 30.0 
                #:dur2 0.0 
                #:loud (db -30)
                #:loud_part (db -25)
                #:pitch  (cent 0 220.0)
                #:dist 10.0))
   (leaf* 25
         (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 220.0) 
                 #:p-high 4.0
                 #:beta 4.0       
                 #:density 2.0
                 #:dist 5.0)))
  (par
   (leaf* 25 
         (bell1 #:dur1 30.0 
                #:dur2 0.0 
                #:loud (db -30)
                #:loud_part (db -25)
                #:pitch  (cent 0 110.0)
                #:dist 10.0))
   (leaf* 25
         (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 110.0) 
                 #:p-high 8.0
                 #:beta 4.0        
                 #:density 2.0
                 #:dist 5.0)))
  (par
   (leaf* 25 
         (bell1 #:dur1 30.0 
                #:dur2 0.0 
                #:loud (db -30)
                #:loud_part (db -25)
                #:pitch  (cent 0 110.0)
                #:dist 5.0))
   (leaf* 25
         (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 110.0) 
                 #:p-high 16.0
                 #:beta 4.0              
                 #:density 2.0
                 #:dist 5.0)))
))

   



;;;..............................................................................

(tl-run
 (par
  (leaf* 30 
        (bell1 #:dur1 35 
               #:dur2 0 
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 0 55.0)
               #:dist 2.0))
  (leaf* 30
        (rw-m2a #:loud (db -45) 
                #:dur 15
                #:f0 (cent 0 55.0)
                #:beta 8
                #:density 2.0))))

(tl-run
 (par
  (leaf* 30 
        (bell1 #:dur1 40 
               #:dur2 0 
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 791 55.0)
               #:dist 2.0))
  (leaf* 30
        (rw-m2a #:loud (db -40) 
                #:dur 15
                #:f0 (cent 791 55.0)
                #:beta 8
                #:density 2.0))))

(tl-run
 (par
  (leaf* 30 
        (bell1 #:dur1 30 
               #:dur2 20 
               #:loud (db -35)
               #:loud_part (db -15)
               #:pitch  (cent 0 110.0)
               #:dist 2.0))
  (leaf* 30
        (rw-m2a #:loud (db -40) 
                #:dur 15
                #:f0 (cent 0 110)
                #:beta 4
                #:density 1.0
                #:dist 2))))
;;; ***
(define (seq-1 (f0 (cent 0 110.)))
  (tl-run
   (par
    (leaf* 30 
          (bell1 #:dur1 30.0
                 #:dur2 20.0 
                 #:loud (db -30)
                 #:loud_part (db -15)
                 #:pitch f0
                 #:dist 2.0))
    (leaf* 30
          (rw-m2a #:loud (db -35) 
                  #:dur 15.0
                  #:f0 f0
                  #:beta 4.0
                  #:density 1.0))
    (seq 
     (pause 10)
     (leaf* 20
           (rw-m2  #:dur 10.
                   #:f0 f0 ; 0 (const f0)
                   #:density_t (const 2.0) 
                   #:pitch-speed_t (const 0.4)
                   #:pitch_t (λ (t) (values 2.0 16.0))
                   #:model ;pdur loud f0 pitch p-range dist azm betar t
                   (lambda (dur loud f0 pitch p-range dist azm betar t) 
                     (rm2a #:dur 5.0 
                           #:loud loud
                           #:dist dist
                           #:beta 0.01
                           #:pitch f0 
                           #:azm azm
                           #:ratio pitch #:range 2))))))))


(seq-1 (cent 0 55.))
(seq-1 (cent 791 55.))
(seq-1 (cent 0 110.))
(seq-1 (cent 791 110.0))

(tl-run
 (par
  (leaf* 30 
        (bell1 #:dur1 30.0
               #:dur2 20.0
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 791 110.0)
               #:dist 2.0))
  (leaf* 30
        (rw-m2a #:loud (db -35) 
                #:dur 15.0
                #:f0 (cent 791 110)
                #:beta 4.0
                #:p-high 16.0
                #:density 1.0))))
 



|#
