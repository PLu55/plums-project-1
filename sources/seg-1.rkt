#lang racket/base

;;; Play sound-model from beatstep pads

(provide (all-defined-out))

(require plums/base
         plums/midi
         plums/math
         plums/random/random
         plums/midi/sampler
        "../sound-models/plate.rkt")

#;(define-syntax (when-note-on stx)
    (syntax-case stx ()
      [(_ what)
       #'(lambda (t n v)
           (when (eq? t 'note-on)
             what))]))

#;(define-syntax (on-beatstep-pad stx)
    (syntax-case stx ()
      [(_ n what)
       #'(send beatstep key-action-set!
          n
          (when-note-on what))]))

(define (dist v (range 60))
  (if (= v 1.0) 0.0 (interp/exp (- 1.0 v) 1 range)))

(define (ran:pos d w)
  (+ (* d pi)(ran:uniform (- w) w)))

(require plums/components/component
         plums/device/beatstep
         plums/base/event)

(component-start 'm2o)

;(require plums/base/event/dp-event)
;(dp-event-add-hook println)

;;; TODO: implement error handling


;(midi-pattern-expand "/midi/#<beatstep>/1/note_(on|off)$")
;(midi-pattern-expand "/midi/#<vi49>/1/note_(on|off)$")


(define sampler-1
  (new sampler%
       (pattern (midi-pattern-expand "/midi/#<beatstep>/1/note_(on|off)$" #:on-error #f))))

(define (bind-key sampler key proc)
  (send sampler bind-key key proc))


(begin
  (define k0 34)
  ;(define device vi49)
  (define vrange 80)
  
  (bind-key sampler-1 k0
        (λ (key vel) 
          (define w (* 0.2 pi))
           (unless (zero? vel)
            (plate-1
             #:dur 1
             #:loud (db -25)
             #:pitch (cent 0 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (bind-key sampler-1 (+ k0 1)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 1
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (bind-key sampler-1 (+ k0 2)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 3
             #:loud (db -25)
             #:pitch (cent 0 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (bind-key sampler-1 (+ k0 3)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 3
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (bind-key sampler-1 (+ k0 4)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 8
             #:loud (db -25)
             #:pitch (cent 0 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm (ran:pos 0.5 w)))))

  (bind-key sampler-1 (+ k0 5)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 8
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (bind-key sampler-1 (+ k0 6)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 8
             #:loud (db -25)
             #:pitch (cent 791 110.0)
             #:gliss 1.0 
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos -0.5 w)))))

  (bind-key sampler-1 (+ k0 13)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 0.5
             #:loud (db -25)
             #:pitch (cent 0 440.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (bind-key sampler-1 (+ k0 15)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 0.05
             #:loud (db -25)
             #:pitch (cent 0 880.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))

  (bind-key sampler-1 (+ k0 15)
        (λ (key vel) 
          (define w (* 0.2 pi))
          (unless (zero? vel)
            (plate-1
             #:dur 0.05
             #:loud (db -25)
             #:pitch (cent 0 880.0)
             #:slope -3
             #:dslope -3
             #:dist (dist vel vrange)
             #:azm  (ran:pos 0.5 w)))))
  )

(define device-2 (midi-port-find "beatstep"))
                
(define sampler-2
  (new sampler%
       (pattern (regexp (format "/midi/~a/1/note_(on|off)$" device-2)))))

(bind-key sampler-2 
          (+ 34 0) ; key 9
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:dur 90
                       #:loud (db -30)
                       #:pitch  (cent 0 27.5)
                       #:slope -3
                       #:n 100
                       #:m 30
                       #:dist 5.0))))

(bind-key sampler-2 
          (+ 34 1) ; key 10
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:pitch  (cent 0 55.0)
                       #:dist 5.0))))

(bind-key sampler-2 
          (+ 34 2) ; key 11
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:pitch  (cent 0 110.0)
                       #:dist 5.0))))

(bind-key sampler-2 
          (+ 34 3) ; key 12
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:pitch  (cent 0 110.0)
                       #:dist 2.0))))

(bind-key sampler-2 
          (+ 34 4) ; key 13
          (λ (key vel) 
            (unless (zero? vel) 
              (plate-1 #:pitch  (cent 0 110.0)
                       #:dist 1.0))))

(bind-key sampler-2 
          (+ 34 5) ; key 14
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:pitch  (cent 791 110.0)
                       #:dist 5.0))))

(bind-key sampler-2 
          (+ 34 6) ; key 15
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:pitch  (cent 0 220.0)
                       #:dist 5.0))))

(bind-key sampler-2 
          (+ 34 7) ; key 16
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:pitch  (cent 0 440.0)
                       #:dist 5.0))))

(bind-key sampler-2 
          (+ 34 8) ; key 1
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:dur 90
                       #:loud (db -40)
                       #:pitch  (cent 0 27.5)
                       #:slope -6
                       #:n 100
                       #:m 30
                       #:dist 5.0
                       #:azm (* 0.8 pi)))))


(bind-key sampler-2 
          (+ 34 9) ; key 2
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:pitch  (cent 791 55.0)
                       #:dist 5.0))))
(bind-key sampler-2 
          (+ 34 10) ; key 3
          (λ (key vel) 
            (unless (zero? vel) 
              (plate-1))))


(bind-key sampler-2 
          (+ 34 11) ; key 4
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:dur 5
                       #:pitch  (cent 0 110.0)
                       #:dist 5.0))))


(bind-key sampler-2 
          (+ 34 12) ; key 5
          (λ (key vel) 
            (unless (zero? vel) 
              (plate-1 #:dur 2
                       #:loud (db -25)
                       #:pitch  (cent 0 110.0)
                       #:dist 1.0))))

(bind-key sampler-2 
          (+ 34 13) ; key 6
          (λ (key vel) 
            (unless (zero? vel) 
              (plate-1 #:dur 2
                       #:pitch  (cent 791 110.0)
                       #:dist 5.0
                       #:azm (* 0.2 pi)))))

(bind-key sampler-2 
          (+ 34 14)  ; key 7
          (λ (key vel) 
            (unless (zero? vel)
              (plate-1 #:dur 2
                       #:pitch  (cent 791 110.0)
                       #:dist 5.0
                       #:azm (* -0.2 pi)))))

#;(let loop ()
  (sleep 1)
  (loop))

#|
 
 (require ;(for-syntax racket/base)
         ;racket/class
         ;racket/math
         ;racket/function

         ;plums/timeline
        ;  plums/sound-model/repository/partials
        ;  plums/sound-model/repository/impulse
        ;  plums/sound-model/core/utils
        ;  plums/device/beatstep
        ;  plums/device/vi49

         ;plums/base/system
         ;plums/base/osc
         ;plums/base/maestro
         ;plums/random
         #;plums/random/fbm
         ;plums/sound-model/repository/iteration
         ;plums/wb/wb_random_walk_1
         ;math/flonum
        ;  "wb-rect-mem.rkt"
        ;  "wb-rw-1.rkt"
        ;  "sound-models/rw.rkt"
        ;  "sound-models/rm.rkt"

         #;"sound-models/bell.rkt")

(dp-event-hooks)
(dp-event-add-hook displayln)
(dp-event-remove-hook displayln)

;;;..................................... new way to bind keys using a sampler ...

(require plums/midi/sampler)

;;; Beatstep has 16 keys pads which are accosiated with midi keys 34-49
;;; Pad numbering is weird, upper row is number 1-8 on the device
;;; but are midi keys 42-49 while the lower row is 9-16 and are midi
;;; keys 34-41

(define (beatstep-key->midi n)
  (cond ((<= 1 n 8)
         (+ n 41))
        ((<= 9 n 16)
         (+ n 25))
        (else
          (error 'beatstep-key->midi "Illegal key: ~a" n))))

(define (midi->beatstep-key n)
  (cond ((<= 34 n 41)
         (- n 25))
        ((<= 42 n 49)
         (- n 41))
        (else
          (error 'midi->beatstep-key "Illegal key: ~a" n))))

(beatstep-key->midi 1)
(beatstep-key->midi 9)

(midi->beatstep-key 34)

(define sampler-1
  (new sampler%
       (pattern #rx"/midi/3/1/note-(on|off)$")))
(send sampler-1 activate)

(sampler-bind-key-sets sampler-1 
                       (curry t4-t ctrl-state-1)
                       key-sets-1
                       scale-1
                       55.0)

;;;------------------------------------------------------------------------------
;;; Korta slag med plate-1 följt av kort rw-m2-t utan efterklang.
;;; Lång och stor efterklang > 6s, fdn size 16


;;;------------------------------------------------------------------------------

(rw-m2a #:loud (db -40) #:dur 20.0 #:f0 (cent 791 55) #:beta 8.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55) #:beta 4.0 #:density 1.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55) #:beta 4.0 #:density 2.0)
(rw-m2a #:loud (db -35) #:dur 20.0 #:f0 (cent 791 55) #:p-high 16 #:beta 4.0 
        #:density 2.0)


(bell1 #:dur1 30.0 
       #:dur2 0.0 
       #:loud (db -40)
       #:loud_part (db -25)
       #:pitch (cent 0 440.0)
       #:slope -8
       #:dist 5.0)

(bell1 #:dur1 30.0 
       #:dur2 30.0 
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch (cent 0 55.0)
       #:dist 10.0)

(define (foo)
  (bell1 #:dur1 30 
         #:dur2 0 
         #:loud (db -30)
         #:loud_part (db -15)
         #:pitch (cent 0 55.0)
         #:dist 10.0))

(rw-m2a #:loud (db -46) #:dur 20.0 #:f0 (cent 0 55.0) #:beta 8.0 #:density 1.0)

(beatstep-pad-handler-set! 
 8
 (λ (t n v)
   (when (eq? t 'note-on)
     (rw-m2a #:loud (db -30) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 16 
             #:beta 6 
             #:density 2.0
             #:dist 10.0))))


(define (shh dur p-dur beta pitch dist dens p-high)
  (λ (t n v)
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
   (λ (t n v)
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
   (λ (t n v)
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
   (λ (t n v)
     (rw-m2a #:loud (db -30) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 8 
             #:beta 6 
             #:density 2.0
             #:dist 10.0)))

  (beatstep-pad-handler-set! 
   11
   (λ (t n v)
     (rw-m2a #:loud (db -30) 
             #:dur 20 
             #:f0 (cent 0 110) 
             #:p-high 16 
             #:beta 6 
             #:density 2.0
             #:dist 10.0)))

  (beatstep-pad-handler-set! 
   11
   (λ (t n v)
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
     (λ (t n v)
       (when (eq? t 'note-on)
         (printf "v: ~a~n" v)
       (bell3 #:dur 5.0
              #:loud (db (+ (* 40 v) -65))
              #:n 15
              #:pitch pitch
              #:slope (+ (* 18 v) -19)
              #:dslope -12
              #:dist 1.0))))))

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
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

(require plums/timeline)
      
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


(require pjong)
(pjong #:pitch (cent 0 80.))
(pjong #:pitch (cent 0 110.))
(pjong #:pitch (cent 0 220.))
(pjong #:pitch (cent 791 220.))

;;;*** snygga transformationer
(thong #:pitch (cent 791 220.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 0 220.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 791 110.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 0 110.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 791 55.) #:dist 10.0 #:p-high 4 #:beta 8.0)
(thong #:pitch (cent 0 55.) #:dist 10.0 #:p-high 4 #:beta 8.0)

(thong #:pitch (cent 791 220.) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 0 220.) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 791 110.) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 0 110.) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 791 55.) #:dist 5.0 #:p-high 8 #:beta 8.0)
(thong #:pitch (cent 0 55.) #:dist 5.0 #:p-high 8 #:beta 8.0)


(thong #:pitch (cent 0 110.) #:dist 2.0 #:p-high 16 #:beta 4.0)
(thong #:pitch (cent 0 110.) #:dist 1.0 #:p-high 32 #:beta 8.0)
(thong #:pitch (cent 791 220.) #:dist 1.0 #:p-high 16 #:beta 8.0)



(thong #:pitch (cent 0 110.) #:dur1 20.0 #:dur2 0.0 #:dur3 0.0 #:dist 2.0 #:p-high 8 #:beta 4.0)
(thong #:pitch (cent 0 220.) #:dur1 20.0 #:dur2 0.0 #:dur3 0.0 #:dist 2.0 #:p-high 8 #:beta 4.0)
(thong #:pitch (cent 791 220.) #:dur1 20.0 #:dur2 0.0 #:dur3 0.0 #:dist 2.0 #:p-high 8 #:beta 4.0)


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
                 #:f0 (cent 0 110.0) 
                 #:p-high 8.0
                 #:beta 8.0
                 #:density 2.0
                 #:dist 5.0))))

(tl-run
 (seq
  (leaf* 25.0
        (bell1 #:dur1 30.0 
               #:dur2 0.0 
               #:loud (db -30)
               #:loud_part (db -25)
               #:pitch  (cent 0 220.0)
               #:dist 10.0))
  (par
   (leaf* 25.0 
         (bell1 #:dur1 30.0 
                #:dur2 0.0 
                #:loud (db -30)
                #:loud_part (db -25)
                #:pitch  (cent 0 220.0)
                #:dist 10.0))
   (leaf* 25.0
         (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 220.0) 
                 #:p-high 4
                 #:beta 4.0              
                 #:density 2.0
                 #:dist 5.0)))
  (par
   (leaf* 25.0
         (bell1 #:dur1 30.0 
                #:dur2 0.0 
                #:loud (db -30)
                #:loud_part (db -25)
                #:pitch  (cent 0 110.0)
                #:dist 10.0))
   (leaf* 25.0
         (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 110.0) 
                 #:p-high 8.0
                 #:beta 4.0              
                 #:density 2.0
                 #:dist 5.0)))
  (par
   (leaf* 25.0 
         (bell1 #:dur1 30.0 
                #:dur2 0.0 
                #:loud (db -30)
                #:loud_part (db -25)
                #:pitch  (cent 0 110.0)
                #:dist 5.0))
   (leaf* 25.0
         (rw-m2a #:loud (db -45) 
                 #:dur 20.0 
                 #:f0 (cent 0 110.0) 
                 #:p-high 16.0
                 #:beta 4.0              
                 #:density 2.0
                 #:dist 5.0)))
))

   



;;;..............................................................................

(require "sound-models/rm.rkt")

(tl-run
 (par
  (leaf* 30 
        (bell1 #:dur1 30.0 
               #:dur2 0.0 
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 0 55.0)
               #:dist 2.0))
  (leaf* 30
        (rw-m2a #:loud (db -40) 
                #:dur 15.0
                #:f0 (cent 0 55.0)
                #:beta 8.0
                #:density 2.0))))

(tl-run
 (par
  (leaf* 30 
        (bell1 #:dur1 30.0 
               #:dur2 0.0 
               #:loud (db -30)
               #:loud_part (db -15)
               #:pitch  (cent 791 55.0)
               #:dist 2.0))
  (leaf* 30
        (rw-m2a #:loud (db -40) 
                #:dur 15.0
                #:f0 (cent 791 55.0)
                #:beta 8.0
                #:density 2.0))))

(tl-run
 (par
  (leaf* 30 
        (bell1 #:dur1 30.0
               #:dur2 20.0 
               #:loud (db -25)
               #:loud_part (db -15)
               #:pitch  (cent 0 110.0)
               #:dist 2.0))
  (leaf* 30
        (rw-m2a #:loud (db -30) 
                #:dur 15.0
                #:f0 (cent 0 110.0)
                #:beta 4.0
                #:density 1.0
                #:dist 2))))

(define f0 100)
;;; *****
(define (seq-1 (f0 (cent 0 110.0)))
  (tl-run
   (par
    (leaf* 30 
          (bell1 #:dur1 30.0
                 #:dur2 20.0 
                 #:loud (db -30)
                 #:loud_part (db -15)
                 #:pitch  f0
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
           (rw-m2  #:dur 20.0
                   #:f0 f0
                   #:density_t (const 2.0) 
                   #:pitch-speed_t (const 0.4)
                   #:pitch_t (as-range (const 2.0)(const 16.0))
                   #:model
                  ;(pdur loud f0 pitch p-range dist azm betar t) 
                   (λ (dur loud f0 pitch p-range dist azm betar t) 
                     (rm2a #:dur 5.0 
                           #:loud loud
                           #:dist dist
                           #:beta 0.01
                           #:pitch f0 
                           #:azm azm
                           #:ratio pitch 
                           #:range 2.0))))))))


(seq-1 (cent 0 55.))
(seq-1 (cent 791 55.))
(seq-1 (cent 0 110.))
(seq-1 (cent 791 110.))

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

;;;..................................................................... junk ...

(define (get-key sampler key)
  (hash-ref (send sampler get-keymap) key))

((get-key sampler-1 34) 34 64)
((get-key sampler-1 35) 35 64)
((get-key sampler-1 36) 36 64)
((get-key sampler-1 37) 37 64)
((get-key sampler-1 38) 38 64)
((get-key sampler-1 39) 39 64)
((get-key sampler-1 40) 40 64)
((get-key sampler-1 47) 47 64)
((get-key sampler-1 49) 49 64)


(dp-event-add-hook displayln)

|#
