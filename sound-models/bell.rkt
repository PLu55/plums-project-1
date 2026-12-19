#lang plums/base

;;; Defines sound-models based on rectangular-membrane-partials. It has two phases
;;; an impulse that starts the process (dur1) and then a remnant phase (dur2)
;;;
;;; A call of bell1 returns a handle on the sound (plums/sound-model/handle),
;;; with which the sound can be killed: the remnant stops and every partial,
;;; also those of the impulse that ring for up to dur1, fades out.
;;;
;;;   (define h (bell1 #:pitch 330.0))
;;;   (sm-kill h #:fade 0.5)            ; fade out over 0.5 s
;;;   (sync (sm-handle-done-evt h))     ; ready once the sound has ended
;;;
;;; The handle is released by itself when the bell has died away. A bell1
;;; called from inside another handled call gets a handle of its own, so
;;; killing the outer handle does not stop it.

(provide bell1
         bell2)

(require racket/function
         plums/base
         plums/math
         plums/sound-model
         plums/sound-model/handle
         plums/sound-model/repository/impulse
         plums/sound-model/repository/iteration
         plums/sound-model/repository/partials)

(define-namespace-anchor a)
(define ns (namespace-anchor->namespace a))
(current-namespace ns)

(def-sound-model (bell1 #:dur1 (dur1 20)                 ; duration of impulse
                        #:dur2 (dur2 20)                 ; duration of remnant
                        #:loud (loud (db -30))           ; overall loudness
                        #:loud_part (loud_part (db -15)) ; relative loud of remnant
                        #:pitch (pitch 220.0)            ; pitch
                        #:n (n 60)                       ; partials in plate in each dim.
                        #:k (k 20)                       ; partials in each critical band left by sieve
                        #:slope (slope -4)               ; spectral amplitude slope
                        #:dslope (dslope -4)             ; spectral duration slope
                        #:azm (azm 0.0)                  ; azimut 
                        #:dist (dist 10.0))              ; distance
  (call-with-sm-handle
   (λ ()
     (define partials (partial-sieve
                       (rectangular-membrane-partials #:np n #:nq n #:Lx 1 #:Ly 1)
                       pitch k))
     (when (> dur1 0.0)
       (imp1 #:dur dur1
             #:loud loud
             #:pitch pitch
             #:beta 0.001
             #:part partials
             #:slope slope
             #:dslope dslope
             #:gliss 0.0
             #:azm azm
             #:dist dist))
     (when (> dur2 0.0)
       (iter12 #:dur dur2
               #:loud_t (const (* loud loud_part))
               #:rf_t (const 1.0)
               #:pitch_t (const pitch)
               #:partials partials
               #:partial-range_t (const 30.0)
               #:partial-dur_t (const 3.4)
               #:betar_t (const 0.3)
               #:density_t (const 500.0)
               #:slope -8
               #:gliss_t (const 0.0)
               #:azm_t (const azm)
               #:dist_t (const dist))))))

(def-sound-model (bell2 #:dur1 (dur1 20) 
                        #:dur2 (dur2 20)
                        #:break (break (const #f))
                        #:loud (loud (db -30)) 
                        #:loud_part (loud_part (db -15)) ; relative loud
                        #:slope (slope -4)
                        #:dslope (dslope -4)
                        #:slope_part (pslope -8)
                        #:pitch (pitch 220.0)
                        #:dist (dist 10.0))
  (define partials (partial-sieve
                    (rectangular-membrane-partials #:np 60 #:nq 60 #:Lx 1 #:Ly 1)
                    pitch 20))
  (imp1 #:dur dur1 #:loud loud #:pitch pitch
        #:beta 0.001
        #:part partials
        #:slope slope #:dslope dslope #:gliss 0.0
        #:azm 0.0 #:dist dist)
  (iter12 #:dur dur2
          #:break_t break
          #:loud_t (const (* loud loud_part))
          #:rf_t (const 1.0)
          #:pitch_t (const pitch)
          #:partials partials
          #:partial-range_t (const 30.0)
          #:partial-dur_t (const 3.4)
          #:betar_t (const 0.3)
          #:density_t (const 500.0)
          #:slope pslope
          #:gliss_t (const 0.0)
          #:azm_t (const 0.0)
          #:dist_t (const dist)))

#|
(bell1)
(bell2 #:dur2 10)

(define h (bell1))
(sm-kill h)
(sm-kill h #:fade 2.0)
|# 



(module+ test
  (require rackunit
           racket/runtime-path
           plums/sound-model/registry)

  (define-runtime-path bell-path "bell.rkt")

  ;; Without a connected rfofs fofs-send sends nothing, but the loops run.
  (test-case "bell1 returns a handle that is released when the sound ends"
    (define h (bell1 #:dur1 0.1 #:dur2 0.3))
    (check-pred sm-handle? h)
    (check-true (sm-handle-alive? h))
    (check-true (and (sync/timeout 2.0 (sm-handle-done-evt h)) #t)))

  (test-case "sm-kill ends bell1 long before its duration"
    (define h (bell1 #:dur2 10.0))
    (check-true (sm-kill h #:fade 0.05))
    (check-true (and (sync/timeout 1.0 (sm-handle-done-evt h)) #t)))

  (test-case "the project loader still registers bell1"
    (define reg (make-sm-proc-registry))
    (sm-registry-load-module! bell-path reg)
    (check-pred sound-model? (sm-registry-get reg 'bell1))))
