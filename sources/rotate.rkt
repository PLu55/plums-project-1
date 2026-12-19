#lang racket

;;; Implements a second order rotating sound model.

(provide rw-m3
         rw-m3b)

(require ;(except-in plums/base log2 sawtooth-+)
         plums/base
         plums/random
         plums/math
         plums/sound-model
         "../sound-models/rm.rkt")

(define (sawtooth-+ t #:frequency (freq 1.0) #:phase (phase 0.0))
   (fraction (+ (* t freq) phase)))

(define (sawtooth-+-λ  #:frequency (freq 1.0) #:phase (phase 0.0))
  (λ (t) (fraction (+ (* t freq) phase))))

(def-sound-model (rw-m3 #:dur (dur 5.0)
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
                        #:pitch-range_t (pitch-range #:exp 1.0 5.0 2.0)
                        #:pitch_t (pitch  #:range #:exp 1.0 100.0 1.0 2.0)
                        #:pitch-speed_t (pitch-speed #:exp 0.2 100.0 5.0)
                        #:pitch-H (pitch-H #:static 0.0 1.0 0.75)
                        #:pitch-warp (pitch-warp #:static -1.0 1.0 0.0)
                        
                        #:azm-rot-freq_t (azm-freq -2.0 2.0 0.0)
                        #:azm-rot-phase (azm-phase #:static 0.0 1.0 0.0)
                        
                        #:dist-start (dist-start #:exp #:static 1.0 20.0 20.0)
                        #:dist_t (dist #:range #:exp 0.99 20.0 0.99 20)
                        #:dist-speed_t (dist-speed #:exp 0.1 500.0 1.0)
                        #:dist-H (dist-H #:static 0.0 1.0 0.75)
                        #:dist-warp (dist-warp #:static -1.0 1.0 0.2))
  (with-split-behavior ((pitch pitch-low pitch-high)
                        (dist dist-low dist-high))

    (define pitch_t (ran:fbm^2 #:start-position pitch-start
                               #:lower-limit_t pitch-low
                               #:upper-limit_t pitch-high
                               #:H pitch-H
                               #:warp pitch-warp
                               #:speed_t pitch-speed))

    (define azm_t (λ (t) (* 2pi (sawtooth-+ t #:frequency (azm-freq t) #:phase azm-phase))))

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

(def-sound-model-proxy (rw-m3b #:dur (dur +inf.0)
                               #:break_t break_t
                               #:pitch pitch
                               #:velocity (velocity 65))
  (rw-m3 #:dur dur
         #:f0 pitch
         #:break_t break_t))

;;;...................................................................... run ...
#|
(plums-init #:verbosity 100 #:except '(open-stage-control))

(rw-m3b #:dur 5.0 #:break_t (const #f) #:pitch 200.)

(require plums/base/plums
         plums/base/init
         plums/components/component
         racket/class
         plums/gui/ostac
         plums/gui/surface
         plums/gui/keyhandler
         "../surface.rkt")

;(surface-data-directory (build-path (plums-path 'proj) "data"))
(set-all-keys-color! 'magenta)
(plums-init #:verbosity 1000)
(verbosity 100)

(define ctrl-state-1 (build-control-state rw-m3))

(begin
  (define data-path (build-path (plums-path 'proj) "data"))
  (define root-1 (new root% (name 'root)))
  (new surface%
       (name 'tab-1)
       (parent root-1)
       (control-state ctrl-state-1)
       (data-path data-path))
  (define ctrl-state-2 (send ctrl-state-1 copy))
  (new surface%
       (name 'tab-2)
       (parent root-1)
       (control-state ctrl-state-2)
       (data-path data-path))
  (void))

(def-sound-model-connection (proc1 #:dur (dur +inf.0)
                                   #:f0 f0
                                   #:break_t break_t)
  rw-m3 ctrl-state-1)

(define (sm1 pitch break_t)
  (proc1 #:dur +inf.0 #:f0 pitch #:break_t break_t))

(def-sound-model-connection (proc2 #:dur (dur +inf.0)
                                   #:f0 f0
                                   #:break_t break_t)
  rw-m3 ctrl-state-2)

(define (sm2 pitch break_t)
  (proc2 #:dur +inf.0 #:f0 pitch #:break_t break_t))


(send (component 'open-stage-control) when-ready
      (thunk (sleep 3.0)(send root-1 load)))

;;;.............................................................. key binding ...

(require plums/midi/sampler
         "../wb-bind-keys.rkt")

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2 
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define keyhandler-1 (send root-1 find-child "tab-1/keyhandler"))
(send keyhandler-1 bind-keys-2-midi alpha-keys #:channel 1)
 
(define keyhandler-2 (send root-1 find-child "tab-2/keyhandler"))
(send keyhandler-2 bind-keys-2-midi alpha-keys #:channel 2)
 
(define sampler-1
  (new sampler%
       (pattern #rx"/midi/[0-9]+/1/note-(on|off)$")))
(send sampler-1 activate)

(define sampler-2
  (new sampler%
       (pattern #rx"/midi/[0-9]+/2/note-(on|off)$")))
(send sampler-2 activate)
;(send sampler-2 deactivate)

(sampler-bind-key-sets sampler-1 sm1 key-sets-1 scale-1 55.0)
(sampler-bind-key-sets sampler-2 sm2 key-sets-1 scale-1 55.0)

(send keyhandler-1 bind-key #\space
  (λ (state)
    (send keyhandler-1 all-keys-off)
    (send keyhandler-2 all-keys-off))
  'tap)
|#
#|
;;;............................................................ plot sawtooth ...

(require plot)
(plot-new-window? #t)
(plot (function (sawtooth-+-λ #:frequency 2.0 #:phase 0.75) 0.0 2.0))
|#
