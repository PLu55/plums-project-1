#lang racket/base

(require racket/flonum
         plums/base
         plums/midi
         plums/components/component
         plums/device/beatstep
         plums/device/vi49
         plums/random/random
         plums/midi/sampler
         "../sound-models/rm.rkt")

(component-start 'm2o)
;(require plums/base/event/dp-event)
;(dp-event-add-hook println)

(define device vi49)
(define device-name (get-field device-name device))
(define pattern
  (midi-pattern-expand
    (format "/midi/#<~a>/1/note_(on|off)$" device-name) #:on-error #f))

(define sampler-1
  (new sampler%
    (pattern (midi-pattern-expand pattern #:on-error #f))))

(define (bind-key sampler key proc)
  (send sampler bind-key key proc))

(define key-0 36)

(define fref 220.0)
(define scale
  (flvector 0.0 110.0 220.0 361.0 407.0 442.0 584.0 791.0 820.0 919.0 1046.0 1109.0))


(bind-key sampler-1 key-0
          (λ (key vel)
            (println "Tjoho!")
            (unless (zero? vel)
              (define pitch (cent (flvector-ref scale (- key key-0)) fref))
              (rm1 #:dur 40 #:pitch pitch #:slope -3 #:dslope -4 #:n 200 #:Lx 7 #:Ly 9))))

(define (midi-key->freq key-0 key fref scale)
  (define-values (oct step) (quotient/remainder (- key key-0) 12))
  (* (expt 2 oct) (cent (flvector-ref scale step) fref)))

(define (bind-keys sampler-1 key-0 key-1 fref scale proc)
  (define proc (mk-key-proc key-0 fref scale))
  (for ((key (in-range key-0 key-1)))
    (printf "k: ~a ~n" key)
    (bind-key sampler-1 key proc)))

(define (mk-key-proc key-0 fref scale)
  (λ (key vel)
    (unless (zero? vel)
      (define pitch (midi-key->freq key-0 key fref scale))
      (rm1 #:dur 40 #:pitch pitch #:dist 10.0 #:slope -6 #:dslope -6 #:n 200 #:Lx 9 #:Ly 9))))


(bind-keys sampler-1 36 (+ 36 50) 110.0 scale mk-key-proc)

((mk-key-proc 46 440.0 scale) 46 64)
((mk-key-proc 46 220.0 scale) 47 64)

(midi-key->freq 46 46 220.0 scale)



