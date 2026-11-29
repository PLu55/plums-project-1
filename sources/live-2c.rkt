#lang racket

;;; This implements the controlling of first order sound models.
;;;
;;; It uses sound-model rw12b which is a random walk process and has default
;;; rectangular-membrane partials.
;;;
;;; TODO: Reimplement how Leap motion is working, using the same ;; method as
;keyhandler
;;;

(require racket/class
         plums/components/component
         plums/base
         plums/gui/ostac/ostac
         plums/gui/ostac/surface
         (except-in plums/gui/ostac/keyhandler alpha-keys)
         plums/midi/midi-keys
         "../sound-models/rw.rkt")

;; Metering output for Maestro
(require plums/base/maestro)

(surface-data-directory (build-path (plums-path 'proj) "data"))
;(plums-init #:verbosity VERBOSITY-LOW)

;;;.................................................................... Setup ...

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2 '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define scale-3 '(221.0 413.9 455.0 595.0 782.0 823.0 1056.0 1106.0 1194.0))

(define scale scale-3)
(define fref-1 110.0)
(define fref-2 55.0)
(define keymap-1 (make-keymap midi-keys-set-1 scale fref-1))
(define midi-channel 1)
(define midi-device (config 'keyhandler-midi-port))
(define midi-pattern (format "/midi/~a/~a/note_(on|off)$" midi-device midi-channel))

(define sm rw12b)

;;;.................................................................. Surface ...

(define root-1 (new root% (name 'root)))

;(define ctrl-state-1 (new control-state% (sound-model rw12)))

;(define ctrl-state-2 (send ctrl-state-1 copy))

(define surface-1
  (new surface%
    (name 'tab-1)
    (parent root-1)
    (project-path project-path)
    (sound-model sm)
    (midi-channel 1)
    (keymap keymap-1)))

(define surface-2
  (new surface%
    (name 'tab-2)
    (parent root-1)
    (project-path project-path)
    (sound-model sm)
    (midi-channel 2)
    (keymap keymap-1)))

;(send (component-get 'open-stage-control) when-ready
;      (λ ()
;        (sleep 0.2)
;        (send root-1 load)))

(define (open-stage-control-start-and-load root)
  (component-start 'open-stage-control)
  (send (component-get 'open-stage-control)
        when-ready
        (thunk (sleep 0.2) (send root load))))

(open-stage-control-start-and-load root-1)

;(send (component-get 'open-stage-control) status)
;(define (hand-r-handler x y z)
;  (send ip-1 ctrl-point-set! (circle x (- 1.0 z)))
;  (send ctrl-panel-1 ctrl-memory-set! (list (- 1 y)) '(13)))

;;;........................................... Mapping surface to sound model ...
;;; This is not needed with the new version of sound-model!!!

#|

;;;................................................................ Debugging ...


(define ctrl-state (get-field ctrl-state surface-1))
(define control-state (get-field control-state ctrl-state))
(define value-state (get-field value-state ctrl-state))


(dp-event-add-hook displayln)
(dp-event-remove-hook displayln)

;;;..............................................................................

(def-sound-model-connection (proc1 #:n (n 1)
                                   #:dur (dur +inf.0)
                                   #:slope (slope -3)
                                   #:fpitch_t fpitch
                                   #:break_t break_t
                                   #:partials partials)
  rw12 ctrl-state-1)

(define (t4-t1 pitch break_t)
  (proc1 #:dur +inf.0
         #:fpitch_t (const pitch)
         #:break_t break_t
         #:partials (partial-sieve
                     (rectangular-membrane-partials
                      #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                     pitch 10)
         ))

(def-sound-model-connection (proc2 #:n (n 1)
                                   #:dur (dur +inf.0)
                                   #:slope (slope -3)
                                   #:fpitch_t fpitch
                                   #:break_t break_t
                                   #:partials partials)
  rw12 ctrl-state-2)

(define (t4-t2 pitch break_t)
  (proc2 #:dur +inf.0
         #:fpitch_t (const pitch)
         #:break_t break_t
         #:partials (partial-sieve
                     (rectangular-membrane-partials
                      #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                     pitch 10)
         ))


#;(define (t4-t ctrl-state pitch breaker)
  (rw12 #:dur +inf.0
        #:n (exact-round ((freeze ctrl-state n))) ;;; <<<--- ???
        #:break_t breaker
        #:loud_t (compose1 db (behavior ctrl-state loud))
        #:pitch_t (const pitch)
        #:partials (partial-sieve
                    (rectangular-membrane-partials
                     #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                    pitch 10)
        #:partial-dur_t (behavior ctrl-state pdur)
        #:partial-range_t (behavior ctrl-state p-range)
        #:slope -3
        #:betar_t (behavior ctrl-state attack)
        #:density_t (behavior ctrl-state density)

        #:pitch-start ((behavior ctrl-state p-start) 0.0)
        #:pitch-H ((behavior ctrl-state p-H) 0.0)
        #:pitch-low_t (behavior ctrl-state pitch 0)
        #:pitch-high_t (behavior ctrl-state pitch 1)
        #:pitch-speed_t (behavior ctrl-state p-speed)

        #:azm-start ((behavior ctrl-state a-start) 0.0)
        #:azm-H ((behavior ctrl-state a-H) 0.0)
        #:azm-center_t (behavior ctrl-state a-cent)
        #:azm-range_t (behavior ctrl-state a-range)
        #:azm-speed_t (behavior ctrl-state a-speed)
        #:azm-circular? #f

        #:dist-start ((behavior ctrl-state d-start) 0.0)
        #:dist-H ((behavior ctrl-state d-H) 0.0)
        #:dist-warp ((behavior ctrl-state d-warp) 0.0)
        #:dist-low_t (behavior ctrl-state dist 0)
        #:dist-high_t (behavior ctrl-state dist 1)
        #:dist-speed_t (behavior ctrl-state d-speed)

        ))

; random azm start
#;(define (t6-t ctrl-state pitch breaker)
  (lambda (pitch (breaker (lambda () t1_brk)))
    (rw12 #:dur +inf.0
          #:n (exact-round ((freeze ctrl-state n)))
          #:break_t breaker
          #:loud_t (compose1 db (behavior ctrl-state loud))
          #:pitch_t (const pitch)

          #:partials (partial-sieve
                      (rectangular-membrane-partials
                       #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                      pitch 10)
          #:partial-dur_t (behavior ctrl-state pdur)
          #:partial-range_t (behavior ctrl-state p-range)
          #:slope -3
          #:betar_t (behavior ctrl-state attack)
          #:density_t (behavior ctrl-state density)

          #:pitch-start ((behavior ctrl-state p-start) 0.0)
          #:pitch-H ((behavior ctrl-state p-H) 0.0)
          #:pitch-low_t (behavior ctrl-state pitch 0)
          #:pitch-high_t (behavior ctrl-state pitch 1)
          #:pitch-speed_t (behavior ctrl-state p-speed)

          #:azm-start ((behavior ctrl-state a-start) 0.0)
          #:azm-H ((behavior ctrl-state a-H) 0.0)
          #:azm-center_t (const (ran:uniform (- pi) pi))
          #:azm-range_t (behavior ctrl-state a-range)
          #:azm-speed_t (behavior ctrl-state a-speed)
          #:azm-circular? #f

          #:dist-start ((behavior ctrl-state d-start) 0.0)
          #:dist-H ((behavior ctrl-state d-H) 0.0)
          #:dist-warp ((behavior ctrl-state d-warp) 0.0)
          #:dist-low_t (behavior ctrl-state dist 0)
          #:dist-high_t (behavior ctrl-state dist 1)
          #:dist-speed_t (behavior ctrl-state d-speed)

          )))



(set-all-keys-color! 'magenta)

;;;.............................................................. key binding ...

(require plums/midi/sampler)

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define keyhandler-1 (send root-1 find-child "tab-1/keyhandler"))
(define keyhandler-2 (send root-1 find-child "tab-2/keyhandler"))

(send keyhandler-1 bind-keys-2-midi alpha-keys #:channel 1)
(send keyhandler-2 bind-keys-2-midi alpha-keys #:channel 2)

(define sampler-1
  (new sampler%
       (pattern #rx"/midi/[0-9]+/1/note_(on|off)$")))
(send sampler-1 activate)

(define sampler-2
  (new sampler%
       (pattern #rx"/midi/[0-9]+/2/note_(on|off)$")))
(send sampler-2 activate)

(sampler-bind-key-sets sampler-1
                       ;(curry t4-t ctrl-state-1)
                       t4-t1
                       key-sets-1
                       scale-1
                       55.0)

(sampler-bind-key-sets sampler-2
                       ;(curry t4-t ctrl-state-2)
                       t4-t2
                       key-sets-1
                       scale-1
                       27.5)


(send keyhandler-1 bind-key #\space
  (λ (state)
    (send keyhandler-1 all-keys-off)
    (send keyhandler-2 all-keys-off))
  'tap)

(send keyhandler-2 bind-key #\space
  (λ (state)
    (send keyhandler-1 all-keys-off)
    (send keyhandler-2 all-keys-off))
  'tap)

(define ostac-port (config 'open-stage-control 'port))

#;(send keyhandler-1 bind-key #\1
      (lambda (state)
        (printf "tab-1 state: ~a~n" state)
        (when (= state 1)
          (osc-send #:port ostac-port '/root 1)
          (send keyhandler-2 reflect-key-state)))
      1)

#;(send keyhandler-2 bind-key #\1
      (lambda (state)
        (printf "tab-2 state: ~a~n" state)
        (when (= state 1)
          (osc-send #:port ostac-port '/root 0)
          (send keyhandler-1 reflect-key-state)))
      1)
|#

#|
;;;................................................................ Debugging ...
; car: contract violation
;   expected: pair?
;   given: '()
; Context (plain; to see better errortrace context, re-run with C-u prefix):
;   /home/plu/Projects/plums/racket/plums/base/event/dp-event-base.rkt:74:0 dp-event-apply-hooks
;   /home/plu/Projects/plums/racket/plums/base/event/dp-event-base.rkt:117:0 dp-event-dispatch
;   /home/plu/Projects/plums/racket/plums/base/osc.rkt:72:8 osc-listner-loop

;;;................................................... ctrl-surface recording ...

(require plums/control-state/control-state-sampling
         )

(define sampler-1 (new control-state-recorder% (control-state ctrl-state-1)))

(send sampler-1 run)
(send sampler-1 stop)

(define seq-1 (get-field sequence sampler-1))
(define player-1 (new control-state-player%
                      (sequence seq-1)
                      (control-state ctrl-state-1)
                      (reflect? #t)
                      (verbose? #t)))

(send player-1 run)
(send player-1 stop)

;;;..............................................................................
(send root-1 activate)
(require plums/components/component)
(component-display-status-for-all)

(send (component 'ardour) start #:force #t)
(send (component 'ardour) kill)



(get-field control-state (send root-1 find-child "tab-1"))

 (send keyhand-1 bind-key #\p (λ (state) (println state)))

(define keyhand-1  (send root-1 find-child "tab-1/keyhandler"))
(define keyhand-2  (send root-1 find-child "tab-2/keyhandler"))

(bind-key-sets (send root-1 find-child "tab-1/keyhandler")
               t6 27.5 #:mode 1)
(bind-key-sets (send root-1 find-child "tab-2/keyhandler")
               t5 27.5 #:mode 0)

(bind-key-sets keyhand-1 t6 27.5 #:mode 1)
(bind-key-sets keyhand-1 t6 27.5 #:mode 0)
(bind-key-sets keyhand-2 t6 27.5 #:mode 1)

(bind-key-sets keyhand-1 t4 55.0)
(bind-key-sets keyhand-2 t5 27.5 #:mode 1)


(bind-key-to-sm keyhand-1 t6 #\p  55.0 )
(bind-key-to-sm keyhand-1 t6 #\o  55.0 784.0)

(define (t6 pitch (breaker (lambda () t1_brk)))
  (bell1 #:dur1 40
       #:dur2 0
       #:loud (db -20)
       #:loud_part (db -15)
       #:pitch  pitch
       #:dist 2.0))
(t1 55)
(begin
  (set! t1_brk #t)
  (sleep 1.0)
  (set! t1_brk #f))


(system-kill sc #t)
(sc-server-start #:restart #t)
(sc-server-start )

(require plums/base/fofs)

(fofs-init fof-AMB3D1OR)

(let ((ctrl-state ctrl-state-1)
      (pitch 80.0))
  (event-add-method
   '/root/tab-1/ctrls/activate
   (lambda (e v)
     (if (= v 1)
         (begin
           (set! t1_brk #f)
           (t1 pitch))
         (set! t1_brk #t)))))

(let ((ctrl-state ctrl-state-1)
      (pitch 55.0))
  (event-add-method
   '/root/tab-1/ctrls/activate
   (lambda (e v)
     (if (= v 1)
         (begin
           (set! t1_brk #f)
           (t1 pitch))
         (set! t1_brk #t)))))

(t1 80)
(t1 55)
;;;................................................................... Tools ...

(require plums/base/event)

(dp-event-hook-set! println)
(dp-event-hook-set!)

(dp-event-get-methods '/root/tab-1/keyhandler)
(dp-event-get-methods '/root/tab-2/keyhandler)

(dp-event-remove-all-methods  '/root/tab-1/keyhandler)
(get-field active? (send root-1 find-child 'tab-1/keyhandler))
(set-field! active? (send root-1 find-child 'tab-1/keyhandler) #t)

(string-split "/root/tab-1/keyhandle" "/")

(send (send root-1 find-child "tab-1")  get-address)
(send (send root-1 find-child "tab-1")  on-activation)
(send (send root-1 find-child "tab-1")  on-activation)

(get-field active? (send root-1 find-child "tab-1") )

(require plums/base/osc)
(osc-send #:port (get-field port root-1) '/root/tab-1 1)
(osc-send #:port (get-field port root-1) '/root/tab-2 1)
(osc-send #:port (get-field port root-1) '/root 1)
(osc-send #:port (get-field port root-1) '/root 0)



(require racket/trace)

(define (setup-ostac root)
  (send root export-to-ostac ("/tmp/ostac.json")

(set-all-keys-color! 'magenta)


(require plums/base/fofs)

(fofs-set-hook fofs-print-hook)
(fofs-set-hook)

;;;.... event timing

(require math/statistics)

(define etime '())

(osc-listener-hook-set!
 (lambda (e)
   (set! etime (cons (event-time e) etime))))

(let loop ((l (reverse etime))

           (r '()))
  (if (null? (cdr l))
      r
      (loop
       (cdr l)
       (cons (- (cadr l)(car l)) r))))

)

(send root-1 export-to-ostac control-surface)
(send root-1 export-to-ostac (build-path project-path "osc" "gui-2.json"))

;;;............................................................. New remains ...

(define (remains4 #:dur (dur 10.0)
                  #:fade-in (fade-in 0.25)
                  #:fade-out (fade-out #f)
                  #:loud (loud (db -40))
                  #:pitch (pitch 70.)
                  #:partials (partials #f)
                  #:density (density 300)
                  #:prange (prange 50.0)
                  #:pdur (pdur 3.4)
                  #:rf (rf 1.0)
                  #:slope (slope 0)
                  #:gliss (gliss 0)
                  #:x_t (x (const 0.0))
                  #:y_t (y (const 1.0)))
  (let ((fade-out (if fade-out fade-out fade-in)))
    (iter12 #:dur dur
            #:loud_t (bpfun/exp (0.0 (* (db -30) loud))
                                ((* fade-in dur) loud)
                                ((* (- 1 fade-out) dur) loud)
                                (dur (* (db -30) loud)))
            #:rf_t (const rf)
            #:pitch_t (const pitch)
            #:partials partials
            #:partial-range_t (const prange)
            #:partial-dur_t (const 3.4)
            #:betar_t (const 0.3)
            #:density_t (const density)
            #:slope slope
            #:gliss_t (const gliss)
            #:azm_t (lambda (t) (atan (x t)(y t)))
            #:dist_t (lambda (t) (sqrt (+ (expt (x t) 2)(expt (y t) 2)))))))

;;;.............................................................. Bind Strip ...
;;;
;;; The idea is: when a bind toggle is activated a hook is set up to catch the
;;; next knob event from the beatstep knobs (or some other device) and then
;;; the hook is calling a binding handler when a knob is touched. The hook
;;; has to be reset when the bind toggle is deactivated.

(require plums/wb/wb-beatstep)

(define beatstep-knob-hook-mem #f)

(define (beatstep-knob-bind-handler ev-1 ev-2)
  (define stripe (first (event-args ev-1)))
  (define ctrl-panel (get-field parent stripe))
  (define bind-tog (send stripe get-child 'bind))
  (beatstep-knob-hook-set! beatstep-knob-hook-mem)
  (set! beatstep-knob-hook-mem #f)
  (set-field! state bind-tog #f)
  (send bind-tog reflect)

  #;(let ((interp (send ctrl-panel find-sibling 2d-interpolator-panel%)))
    (if (get-field mask interp)
        (get-field ctrl-info ctrl-panel)))

  (beatstep-bind-knob
   (- (first (event-args ev-2)) 101)
   (get-field control-state ctrl-panel)
   (get-field name stripe)))

; how to solve multiple bind selections
(define (on-bind-alert ev-1 obj-1 state)
  (cond ((= state 1.0)
         (set! beatstep-knob-hook-mem (beatstep-knob-hook))
         (beatstep-knob-hook-set!
          (lambda (ev-2 . args)(beatstep-knob-bind-handler ev-1 ev-2))))
        (else
         (beatstep-knob-hook-set! beatstep-knob-hook-mem)
         (set! beatstep-knob-hook-mem #f))))

(event-add-method '/bind-alert on-bind-alert)

;;; The event module needs to be overhauled
;;; It's confusing how events should be sent
;;; The main idea is that events are queued in the Maestro module:
;;; (maestro-schedule-delayed fn [dt 0.0][label #f][args '()])
;;; creates an event and schedule it.
(define (event-schedule event
                        #:delay (delay 0.0)
                        #:args (args '()))
  (define fun
  (maestro-schedule-delayed fn delay #f args)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(grep "ambdec")


(define (get-pitch f0)
  (values (* f0 ((behavior ctrl-state-1 pitch 0) 0.0))
          (* f0 ((behavior ctrl-state-1 pitch 1) 0.0))))


(get-pitch 70)

(define (rw12 #:dur (dur 5.0)
              #:n (n 1)
              #:break_t (break (const #f))
              #:loud_t (loud (const (db -30)))
              #:pitch_t (pitch (const (cent 0 55)))
              #:partials (partials free-bar-partials)
              #:partial-dur_t (partial-dur (const 0.4))
              #:partial-range_t (partial-range (const 2.0))
              #:density_t (density (const 500.0))
              #:betar_t (betar (const 0.3))
              #:pitch-start (pitch-start 1.0)
              #:pitch-warp (pitch-warp 0.0)
              #:pitch-low_t (pitch-low (const 1.0))
              #:pitch-high_t (pitch-high (const 2.0))
              #:pitch-speed_t (pitch-speed (const 1.0))
              #:slope (slope -9)
              #:azm-start (azm-start 0.0)
              #:azm-speed_t (azm-speed (const 0.1))
              #:azm-low_t (azm-low (const (- pi)))
              #:azm-high_t (azm-high (const pi))
              #:azm-circular? (azm-circular #f)
              #:dist-speed_t (dist-speed (const 0.1))
              #:dist-start (dist-start 20.0)
              #:dist-warp (dist-warp -0.1)
              #:dist-low_t (dist-low (const 0.0))
              #:dist-high_t (dist-high (const 20.0)))
  (for ((i (in-range n)))
    (iter12 #:dur dur #:break_t break
            #:loud_t loud #:partial-range_t partial-range #:pitch_t pitch
            #:slope slope #:partial-dur_t partial-dur  #:betar_t betar
            #:density_t density #:partials partials
            #:rf_t (ran:random-walk/2^ #:start-position pitch-start
                                       #:std_t pitch-speed
                                       #:lower-limit_t pitch-low
                                       #:upper-limit_t pitch-high
                                       #:warp pitch-warp)
            #:azm_t (ran:random-walk #:start-position azm-start
                                     #:std_t azm-speed
                                     #:lower-limit_t azm-low
                                     #:upper-limit_t azm-high
                                     #:circular? azm-circular)
            #:dist_t (ran:random-walk #:start-position dist-start
                                      #:std_t dist-speed #:warp dist-warp
                                      #:lower-limit_t dist-low
                                      #:upper-limit_t dist-high))))

(let ((pitch 220.0))
  (rw12  #:loud_t (const (db -40))
         #:pitch_t (const pitch)
         #:partials (partial-sieve (rectangular-membrane-partials #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                                   pitch 40)
         #:slope -3
         #:pitch-speed_t (const 1.5)
         #:pitch-low_t (const 1.0)
         #:pitch-high_t (const 20.0)
         #:density_t (const 50)
         #:dist-start  0.0
         #:dist-high_t (const 1.0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(imp1 #:dur 1.5 #:pitch 440 #:slope -3 #:dslope -9 #:beta 0.001 #:part free-bar-partials)

(define (rw13 #:dur (dur 5.0)
              #:n (n 1)
              #:break_t (break (const #f))
              #:loud_t (loud (const (db -30)))
              #:pitch_t (pitch (const (cent 0 55)))
              #:density_t (dencity (const 10))
              #:pdur_t (pdur (const 0.5))
              #:slope -6)

  (for/time (t gt dur (break))
            ([rf (rf_t t)]
             [rfreq  (ran:log2 rf (* rf (partial-range t)))]
             [loud (loudness t)]
             [ampl (* (fslope rfreq slope) loud)]
             (imp1 #:dur 1.5
                            #:pitch 440
                            #:slope slope
                            #:dslope -9
                            #:beta 0.001
                            #:part free-bar-partials)))
            (delay (ran:exp (/ pdur (density t)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(bind-key #\q
          (lambda (state)
            (bell1 #:loud (db -25)
                   #:loud_part (db -15)
                   #:pitch  (cent 784 220.0)
                   #:dist 10.0)))

(bind-key #\p
          (lambda (state)
            (bell1 #:dur1 30
                   #:dur2 20
                   #:loud (db -20)
                   #:loud_part (db -15)
                   #:pitch  (cent 0 80.0)
                   #:dist 2.0)))

(bell1 #:dur1 30
       #:dur2 20
       #:loud (db -20)
       #:loud_part (db -15)
       #:pitch  (cent 0 27.5)
       #:dist 10.0)

(bell1 #:dur1 30
       #:dur2 40
       #:loud (db -25)
       #:loud_part (db -15)
       #:pitch  (cent 0 55.0)
       #:dist 2.0)

(bell1 #:dur1 30
       #:dur2 20
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 70.0)
       #:dist 10.0)

(bell1 #:dur1 30
       #:dur2 20
       #:loud (db -20)
       #:loud_part (db -15)
       #:pitch  (cent 220 70.0)
       #:dist 2.0)

(bell1 #:dur1 30
       #:dur2 20
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 140.0)
       #:dist 10.0)

(bell1 #:dur1 30
       #:dur2 20
       #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 220 140.0)
       #:dist 10.0)

(bell1 #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  220.0
       #:dist 10.0)

(bell1 #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 220  220.0)
       #:dist 10.0)

(bell1 #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 784 220.0)
       #:dist 10.0)

(bell1 #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 440.0)
       #:dist 10.0)

(bell1 #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 440.0)
       #:dist 10.0)

(bell1 #:loud (db -25)
       #:loud_part (db -15)
       #:pitch  (cent 220 440.0)
       #:dist 10.0)

(bell1 #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 784 440.0)
       #:dist 10.0)

(bell1 #:loud (db -30)
       #:loud_part (db -15)
       #:pitch  (cent 0 880.0)
       #:dist 10.0)

(/ 3 (+ 1 (/ 2 (sqrt 2))) 2)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Junk yard
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(send ctrl-state-1 get-selected)
(require (prefix-in rkt: racket/system))
(rkt:process "/usr/local/bin/ambdec_cli /usr/local/share/ambdec/presets/octagon-1h0v_plu1.ambdec")

(rkt:process
 (string-append "/usr/local/bin/ambdec_cli "
                "/usr/local/share/ambdec/presets/"
                "octagon-1h0v_plu1.ambdec"))

(rkt:process "/usr/local/bin/ambdec")

(define (ambdec-connect (N 4)
                        (ambdec-prefix "Ambdec:in.")
                        (ardour-prefix "ardour:AmbDecO1D2/audio_out\\ "))
  (for ((i (in-range N)))
    (jack-connect (string-append ardour-prefix (number->string (add1 i)))
                  (string-append ambdec-prefix (number->string i))
                  )))

(ambdec-connect)


(define strp (send ctrl-panel-1 get-child 'pdur))
(get-field height (send ctrl-panel-1 get-child 'pdur))

(get-field height (send strp get-child 'v))

(define ol (get-field observers ctrl-state-1))

(for ((cp  (get-field observers ctrl-state-1)))
  (println (get-field name cp)))

(eq? (first ol)(second ol))

(for*/list ((a ol)(b ol))
  (eq? a b))

;;;................................................ problems with key-handler% ...
;;;
;;; key-handler% bind to a general event-handler which overloads the one
;;; that we try to set. How to solve this problem?

(hash-ref event-current-dispatch-table  '/root/tab-1/keyhandler/knob)
(procedure?

;;;................................................ problems with reflections ...
;;;
;;; Reflections of the control-state% take to much power. The
;;; computational demand can be lower by implementing a periodic
;;; update instead of triggering the reflection by changes.

(set-field! period (get-field observer ctrl-panel-1) 0.5)



(define kh (send tab-1 get-child 'keyhandler))
(get-field mode kh)

(send kh activate)

 event-current-dispatch-table


(interface->method-names intf)

(field-names 2d-interpolator-panel%)

(object-info ctrl-state-1)
(field-names ctrl-state-1)
(class-info 2d-interpolator-panel%)
(class-info panel%)

(interface->method-names (class->interface  2d-interpolator-panel%))

(field-names ctrl-state-1)


((lambda (ci) (not (memq (control-info-name ci) '(azm a-speed))))
 (list-ref (get-field ctrl-info ctrl-state-1) 10))
(filter-not  (lambda (ci) (memq (control-info-name ci) '(azm a-speed)))
 (get-field ctrl-info ctrl-state-1))

; select tab in ostac
(osc-send #:port 9100 '/root 1)


;;;............................................................. key-handler% ...

(define (get-key-handles root)
  (for/list ((tab (get-field tabs root)))
    (findf (lambda (x) (is-a? x key-handler%)) (get-field widgets tab))))

(send (car (get-key-handles root-1)) dump-action-table)
(send (car (get-key-handles root-1)) activate)
(get-field active? (car (get-key-handles root-1)))
(send (car (get-field tabs root-1)) on-activation)



(define keyhand-1 (findf (lambda (x) (is-a? x key-handler%)) (get-field widgets tab-1)))
(define keyhand-2 (findf (lambda (x) (is-a? x key-handler%)) (get-field widgets tab-2)))

1
(define (get-tab-index tab)
  (index-of (get-field tabs (get-field parent tab)) tab))

(get-tab-index kh-1)

(get-field bypass (send kh-1 get-child 'knob))



(index-of (get-field tabs  (get-field parent (get-field parent kh-1)))
          (get-field parent kh-1))


(for ((tab (get-field tabs  (get-field parent (get-field parent kh-1)))))
  (println (get-field name tab)))
(index-where (lambda (x) (is-a? x key-handler%))

(get-field id (get-field parent (get-field parent kh-1)))
(send (get-field parent (get-field parent kh-1)) get-address)

(get-field tabs root-1)

(define tabs (get-field tabs  (get-field parent (get-field parent kh-1))))
(eq? tab-2 (list-ref tabs 0))

(send root-1 generate-ostac-data)

(send root-1 export-to-ostac "/tmp/t.json")
 (require racket/rerequire)
(dynamic-rerequire 'plums/gui/ostac/ostac)
 (require plums/gui/ostac/ostac)

(current-module-path-for-load 'plums/gui/ostac/ostac)

(send kh-1 generate-ostac-data)

(generic ostac-object% generate-ostac-data)

(send tab-1 index)
(send tab-2 index)

(get-field name (get-field parent keyhand-1))
(send (get-field parent keyhand-1) index)
(get-field name (get-field parent keyhand-2))
(send (get-field parent keyhand-2) index)
(set-key-color!"0000ff" 97 'blue)aawqa
(set-key-color! (integer->char 97) 'blue)

;;;............................................................. debuggin 2di ...

ip-1
    (field (states #f)
           (points #f)
           (control-state #f)
           (file-list #f)
           (mask #f)
           (inhibit-mask (mutable-seteqv))
           (edit-point-state #f))

(get-field states ip-1)
(get-field points ip-1)
(get-field control-state ip-1)
(get-field mask ip-1)
(get-field inhibit-mask ip-1)
(get-field edit-point-state ip-1)

(send (get-field peer ip-1) get-selected)


(send ip-1 set-mask! '(2 8))

(get-field my-on-event ip-1)


(event-add-method '/root/tab-1/interpolator/i foo)

(define lps '())

(define (foo e . ps)
  (when lps
    (printf "n: ~a~n"
            (for/last ((p ps)
                       (lp lps)
                       (i (in-naturals)))
              #:final (not (= p lp ))
              (when (not (= p lp))
                (printf "p: ~a lp: ~a~n" p lp))
              i)))
  (set! lps ps))

"{\"CSS\":\".pad-0 {--color-custom: red;}.pad-9 {--color-custom: yellow;}\"}"

(define (highlite-pad (i #f))
  (define args
    (string-append
     "{\"css\":\".pad-0 {--color-custom: red;}"
     (if i (format ".pad-~a {--color-custom: yellow;}\"}" i) "\"}")))
  (println args)
  (osc-send #:port 9100 '/EDIT "/root/tab-1/interpolator/i" args))

(define (highlite-pad (i #f))
  (when (and i (< i (num-of-points)))
    (define args
      (string-append
       "{\"css\":\".pad-0 {--color-custom: red;}"
       (if i (format ".pad-~a {--color-custom: yellow;}\"}" i) "\"}")))
    (println args)
    (osc-send  #:host (get-field host root) #:port (get-field port root)
               '/EDIT (get-multixy-addr) args)))





(highlite-pad 13)

(osc-send #:port 9100 '/EDIT "/root/tab-1/interpolator/i" "{\"css\":\".pad-0 {--color-custom: red;}.pad-9 {--color-custom: yellow;}\"}")

(osc-send #:port 9100 '/EDIT "/root/tab-1/interpolator/i" "{\"css\":\"pluppenutt\"}")

; get current value (positions) first arg is id the rest is points
(osc-send #:port 9100 '/GET  "localhost:9000" "/root/tab-1/interpolator/i" )

(define target
  (format "~a:~a"
          (osc-listener-host (osc-current-listener))
          (osc-listener-port (osc-current-listener))))
(osc-send #:port 9100 '/GET/#  target "/root/tab-1/interpolator/i" )




(require plums/base/osc)

(osc-send #:port 9100 '/root 0)

(begin
  (define x 1)
  x)

(for/last ((i (in-naturals)))
  #:last (> i 3)
  i)

 (lambda (t)(db ((behavior ctrl-state loud) t)))
(define fn (compose1 db (behavior ctrl-state-1 loud)))
(fn 0)

(require plums/components/component)

(get-field process-info (component 'ardour))
(component-kill  (component 'ardour))

(send  (component 'ardour) kill)
(send  (component 'ardour) start #:force #t)
(send (component 'ardour) process-id)
(send (component 'ardour) process-status)
(send (component 'ardour) command-args)
(send (component 'ardour) error-message)

(surface-data-directory)
surface%

+nan.0


;;;.................................................................... tests ...

(define ctrl-state ctrl-state-1)
(define (test-sm #:dur (dur 5.0)
              #:n (n 1)
              #:break_t (break (const #f))
              #:loud_t (loud (const (db -30)))
              #:pitch_t (pitch (const (cent 0 55)))
              #:partials (partials free-bar-partials)
              #:partial-dur_t (partial-dur (const 0.4))
              #:partial-range_t (partial-range (const 2.0))
              #:density_t (density (const 500.0))
              #:betar_t (betar (const 0.3))
              #:pitch-start (pitch-start 1.0)
              #:pitch-H (pitch-H 0.5)
              #:pitch-warp (pitch-warp 0.0)
              #:pitch-low_t (pitch-low (const 1.0))
              #:pitch-high_t (pitch-high (const 2.0))
              #:pitch-speed_t (pitch-speed (const 1.0))
              #:slope (slope -9)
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


  )

((compose1 db (behavior ctrl-state loud)) 0.0)

((behavior ctrl-state loud) 0.0)

(define (t4-t ctrl-state pitch breaker)
  (rw12 #:dur +inf.0
        #:n 1
        #:break_t breaker
        #:loud_t (compose1 db (behavior ctrl-state loud))
        #:pitch_t (const pitch)
        #:partials (partial-sieve
                    (rectangular-membrane-partials
                     #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                    pitch 10)
        #:partial-dur_t (behavior ctrl-state pdur)
        #:partial-range_t (behavior ctrl-state p-range)
        #:slope -3
        #:betar_t (behavior ctrl-state attack)
        #:density_t (behavior ctrl-state density)

        #:pitch-start ((behavior ctrl-state p-start) 0.0)
        #:pitch-H ((behavior ctrl-state p-H) 0.0)
        #:pitch-low_t (behavior ctrl-state pitch 0)
        #:pitch-high_t (behavior ctrl-state pitch 1)
        #:pitch-speed_t (behavior ctrl-state p-speed)

        #:azm-start ((behavior ctrl-state a-start) 0.0)
        #:azm-H ((behavior ctrl-state a-H) 0.0)
        #:azm-center_t (behavior ctrl-state a-cent)
        #:azm-range_t (behavior ctrl-state a-range)
        #:azm-speed_t (behavior ctrl-state a-speed)
        #:azm-circular? #f

        #:dist-start ((behavior ctrl-state d-start) 0.0)
        #:dist-H ((behavior ctrl-state d-H) 0.0)
        #:dist-warp ((behavior ctrl-state d-warp) 0.0)
        #:dist-low_t (behavior ctrl-state dist 0)
        #:dist-high_t (behavior ctrl-state dist 1)
        #:dist-speed_t (behavior ctrl-state d-speed)

        (require plums/base)

(define thread-1
  (thread
   (thunk
    (let ((t0  (maestro-time)))
      (let loop ((t (- (maestro-time) t0)))
        (when (< t 10.0)
          (printf "~a~n"  ((behavior ctrl-state loud) t))
          (sleep 0.1)
          (loop (- (maestro-time) t0))))))))

;;;.................................................. debugging control-state ...
(require racket/flonum)
(let ((beh (behavior ctrl-state-1 pdur)))
  (for ((i (in-range 100)))
    (printf "c: ~a v: ~a bv: ~a~n"
            (flvector-ref (get-field control-state ctrl-state-1) 0)
            (flvector-ref (get-field value-state  ctrl-state-1) 0)
            (beh 1))
  (sleep 0.3)))



(define observer (car (get-field observers ctrl-state-1)))
(get-field peer observer)
(get-field dirty? observer)
(send observer notify #t)
(begin
  (send observer notify #t)
  (get-field dirty? observer))

(send (get-field peer observer) reflect)
(get-field  inhibit-reflections? (get-field peer observer))
(define childs (send (get-field peer observer) get-children))
(send (car childs) get-children)

(eq? (get-field control-state (get-field peer observer))
     ctrl-state-1)

(send ctrl-state-1 dump-values)
(send ctrl-state-1 reflect)

(send root-1 find-child  "tab-1/interpolator/i")
(send root-1 find-child  "/root-1/tab-1/interpolator/i")

(get-field id root-1)
(get-field id (send root-1 get-root))

(define i (send root-1 find-child  "/root-1/tab-1/interpolator/i"))

(get-field id i)

;;;................................................... debugging key-handling ...

(dp-event-get-methods '/root/tab-1/keyhandler)
(dp-event-get-methods '/root/tab-2/keyhandler)

(define brk1 #f)
(set! brk1 #t)
(define pitch 220)
(t4-t1 pitch (λ (x) brk1))

(rw12 #:fpitch_t (const pitch))
(procedure-arity t4-t1)

(procedure-keywords rw12)
(define foo (λ any any))
(foo 1  32)

(require racket/class
         plums/components/component)
(component-get 'jfofs)
(component-populate-components)
(send (component-get 'jfofs) kill)
(require syntax/modresolve)
(resolve-module-path (variable-reference->module-path-index (#%variable-reference))) #f))
 (module-path-index-resolve (variable-reference->module-path-index (#%variable-reference)))
(resolved-module-path-name  (module-path-index-resolve (variable-reference->module-path-index (#%variable-reference))))
|#
