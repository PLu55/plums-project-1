#lang racket

;;; It uses sound-model rw5fwhich is a random walk process and has default
;;; harmonic series slice partials.

(require racket/runtime-path
         plums/base
         plums/midi/midi-keys
         plums/components/component
         plums/gui/ostac/ostac
         plums/gui/ostac/keyhandler
         plums/gui/ostac/surface
         plums/sound-model/repository/random-walk)

(set-all-keys-color! 'magenta)
;(set-all-keys-color! 'red)
;(plums-init #:verbosity 10)

;(define-runtime-path here ".")
;(plums-path-set! 'proj here)
(surface-data-directory (build-path (plums-path 'proj) "data"))

;;;................................................................... Scales ...

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2 
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define fref-1 110.0)
(define fref-2 55.0)
(define keymap-1 (make-keymap midi-keys-set-1 scale-2 fref-1))

;;;.................................................................. Surface ...

(define root-1 (new root% (name 'root)))

(define surface-1
  (new surface%
    (name 'tab-1)
    (parent root-1)
    (project-path (plums-path 'proj))
    (sound-model rw5f)
    (midi-channel 1)
    (keymap (make-keymap midi-keys-set-1 scale-1 fref-1))))

(define surface-2
  (new surface%
    (name 'tab-2)
    (parent root-1)
    (project-path (plums-path 'proj))
    (sound-model rw5f)
    (midi-channel 2)
    (keymap (make-keymap midi-keys-set-1 scale-1 fref-1))))

(define (open-stage-control-start-and-load root)
  (component-start 'open-stage-control)
  (send (component-get 'open-stage-control)
        when-ready
        (thunk (sleep 0.2) (send root load))))

(open-stage-control-start-and-load root-1)

;;;.............................................................. key binding ...
#|
(require plums/base/list)
(require racket/math
         racket/class
         racket/function
         plums/base
         plums/math
         plums/midi/midi-keys
         plums/components/component
         plums/random/fbm
         plums/sound-model
         plums/gui/ostac
         plums/gui/keyhandler
         "sound-models/rw.rkt"
         plums/gui/surface
         ;"surface.rkt"
         ;"wb-bind-keys.rkt"
         )

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2 
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define (make-keymap keys-set scale fref)
  (flatten1
  (for/list ((ks (in-list keys-set))
             (oct (in-naturals)))
    (for/list ((k (in-list ks))
               (s (in-list scale)))
      (list k (cent s (* fref (expt 2 oct))))))))

(define keyhandler-1 (send root-1 find-child "tab-1/keyhandler"))
(define keyhandler-2 (send root-1 find-child "tab-2/keyhandler"))

;;; TODO: this should be the default case.
(send keyhandler-1 bind-keys-2-midi alpha-keys #:channel 1)
(send keyhandler-2 bind-keys-2-midi alpha-keys #:channel 2)

#;(define sampler-1
  (new pitched-sm-sampler%
       (sm-proc proc1)
       (pattern #rx"/midi/[0-9]+/1/note_(on|off)$")
       (keymap (make-keymap  midi-keys-set-1 scale-1 55.0))))

#;(define sampler-2
  (new pitched-sm-sampler%
       (sm-proc proc2)
       (pattern #rx"/midi/[0-9]+/2/note_(on|off)$")
       (keymap (make-keymap  midi-keys-set-1 scale-1 27.5))))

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
|#
#|

(define keymap-1 (make-keymap  midi-keys-set-1 scale-1 55.0))



;(send sampler-1 activate)

(define sampler-2
  (new sampler%
       (pattern #rx"/midi/[0-9]+/2/note_(on|off)$")))
;(send sampler-2 activate)




(send sampler-1 bind-keys keymap)
(sampler-bind-key-sets sampler-1 sm1 midi-keys-set-1 scale-1 55.0)
(sampler-bind-key-sets sampler-2 sm2 midi-keys-set-1 scale-1 27.5)



;;; TODO: problem that osc-listener-current is bound to #f
;;; This is a quick fix!
;;; Doesn't work with all-keys-off 

(define ostac-port (config 'open-stage-control 'port))

(define osc-listner (osc-listener-current))

#;(send keyhandler-1 bind-key #\1
      (λ (state)
        (when (send keyhandler-1 is-active?)
          (printf "tab-1 state: ~a~n" state)
          (osc-send #:listener osc-listner #:port ostac-port '/root 0)
          (send keyhandler-1 reflect-key-state)))
      'tap)

#;(send keyhandler-2 bind-key #\2
      (λ (state)
          (printf "tab-2 state: ~a~n" state)
          (osc-send #:listener osc-listner #:port ostac-port '/root 1)
          (send keyhandler-2 reflect-key-state)) 
      'tap)

|#
#|
;;;.................................................................. Testing ...

(set-field! pattern sampler-1 #rx"/midi/[0-9]+/1/note_(on|off)$")

(proc1 #:dur 30.0 #:pitch 110.0 #:break_t (const #f))

;;;..............................................................................

(require racket/class
         plums/base/init
         plums/components/component
         plums/base/jfofs
         plums/sound-model/repository/impulse)

(define ip (send root-1 find-child "/root/tab-1/interpolator"))

(vector-count identity (get-field states ip))
(vector-count identity (get-field points ip))



;;;
(require plums/base/maestro)
(maestro-latancy)
(maestro-latancy 0.050)
(maestro-running?)
(maestro-current-loop maestro-loop)
(maestro-current-loop maestro-loop-hard)
(maestro-start)

(send ip num-of-points)

(get-field points ip)
(get-field control-state ip)
(send ip reflect)
(vector-ref (get-field points ip) 5)
(vector-set! (get-field points ip) 5 #f)

(plums-init #:except '(open-stage-control))
(send ip remove-state 5)

jfofs
(component-start 'jfofs)
(component-kill 'jfofs)
(send (component-get 'jfofs) connect)

(jfof-init)

(send keyhandler-1 dump-action-table)
((send keyhandler-1 get-action #\space) 0)

;;;........................................... new sound-model implementation ...

(sound-model-srcloc rw5f)
(procedure-arity  proc2)
(procedure-keywords proc2)

(define (sm2 pitch break_t)
  (proc2  #:dur +inf.0 #:pitch pitch #:break_t break_t))

(procedure-arity rw5f)
(procedure-keywords rw5f)
(rw5f #:pitch 110.0)

(require plums/base/event)
(dp-event-add-hook println)
(dp-event-remove-hook println)

(osc-send #:port 9100 #"/hupp" 1234)

(require plums/sound-model
         plums/base/event)

(define ctrl-state-1 (build-control-state rw5f))
(define proc1 (sm-connect rw5f ctrl-state-1))
(define brk-1 #f)
(set!  brk-1 #f)
(define (breaker-1) brk-1)

(proc1  #:break_t breaker-1 #:pitch 110.0)
(define (rw-5d-1 pitch vel)
  (printf "rw-5d-1 ~a ~a~n" pitch vel)
  (proc1 #:break_t vel #:pitch pitch))


#;(sampler-bind-key-sets sampler-1 
                       rw-5d-1
                       key-sets-1
                       scale-1
                       55.0)

(rw-5d-1 100 breaker-1)

(define (list-controls ctrl-state)
  (for/list ((c (get-field ctrl-info ctrl-state)))
    (define name (control-info-name c))
      (list name 
            (send ctrl-state-1 value-get-by-name name)
            (send ctrl-state-1 control-get-by-name name))))

(list-controls ctrl-state-1)
(hash-ref (send ctrl-state-1 dump-values) 'loud_t)

(begni
  (define data-path (build-path project-path "data"))
  (define root-1 (new root% (name 'root)))
  
  (new surface-1%
       (name 'tab-1)
       (parent root-1)
       (ctrl-state ctrl-state-1)
       (data-path data-path))
  (define ctrl-state-2 (send ctrl-state-1 copy))
  (new surface-1%
       (name 'tab-2)
       (parent root-1)
       (ctrl-state ctrl-state-2)
       (data-path data-path))
  (void))

(send root-1 reflect)
(send root-1 activate)
(send root-1 setup)
(send ctrl-state-1 reflect)
(send ctrl-state-2 reflect)

(send ctrl-state-1 get-all-info 'name)
(send ctrl-state-1 get-all-info 'type)

(send cs-1 value-set-by-name! 'loud_t 0.1 #:reflect #t)
(send cs-1 value-get-by-name 'loud_t)
(send cs-1 control-set-by-name! 'loud_t 0.0 #:reflect #t)
(send cs-1 control-get-by-name 'loud_t)
(get-field value-state cs-1)
(get-field control-state cs-1)


(send cs-1 controls)
(get-field value-state cs-1)

(dp-event-add-hook println)
(dp-event-remove-hook)
(dp-event-dispatch-table)

(proc #:dur 10.0  #:pitch 110.0)

(define brk-1 #f)
(define brk-1 #t)
(define (breaker-1) brk-1)
(rw-5d-t cs-1 110  breaker-1)

(rw-5d-t rw-m2-state 110  breaker-1)

(send rw-m2-state control-info-get 'pitch-start)
(for/list ((c (get-field ctrl-info rw-m2-state)))
  (control-info-name c))

(send (component-get 'open-stage-control) start)
(verbosity 100)

(component-start 'open-stage-control)
(component-kill 'open-stage-control)
(send (component-get 'open-stage-control) is-ready?)
(send (component-get 'open-stage-control) is-running?)
(send (component-get 'open-stage-control) process-id)
(send (component-get 'open-stage-control) process-status)
(send (component-get 'open-stage-control) process-running?)
(send (component-get 'open-stage-control) is-started?)

;;;.............................................................. Leap motion ...

#;(begin
  (define tab-2 (new tab% (name 'tab-2)(parent root-1)))
  (define ctrl-state-2 (send rw-m2-state copy))
  (define ctrl-panel-2
    (new ctrl-panel%
         (name 'ctrls-2)
         (parent tab-2)
         (width 440)
         (height 600)
         (control-state ctrl-state-2)))
  #;(new state-memory-panel% 
       (name 'mem-2)
       (parent tab-2)
       (peer ctrl-panel-2))
  (define ip-2
    (new 2d-interpolator-panel% 
         (name 'interpolator)
         (parent tab-2)
         (peer ctrl-panel-2)
         (width 900)
         (height 1060)
         (directory (build-path project-path "data"))))
  #;(define ip2d-rec-2
    (new 2d-ip-recorder%
         (name 'ip2d-rec)
         (parent tab-2)
         (left 480)
         (top 360)))
  (define keyhand-2
    (new key-handler%3
         (name 'keyhandler) 
         (parent tab-2)
         (top 1000)
         (left 0)
         (active? #t)))
  (define leap-2
    (new leap-panel% (name 'leap)
         (parent tab-2)
         (top 600)
         (left 0)
         (on-fist-r
          (lambda (v)
            (if v
                (begin
                  (set! t2_brk #f)
                  (t2))
                (set! t2_brk #t))))))
  )

#;(define (hand-r-handler x y z)
  (send ip-1 ctrl-point-set! (circle x (- 1.0 z)))
  (send ctrl-panel-1 ctrl-memory-set! (list y) '(13)))

;(set-field! on-hand-r-pos leap-1 hand-r-handler)
;
;;;................................................................ Junk yard ...

(get-field name (second (get-field tabs root-1)))

(write-json (send root-1 generate-ostac-data))

(get-field state-mem ip-2)
(for ((c (get-field widgets (get-field state-mem ip-2)
(get-field parent ip-2))))
(set-field! state-mem ip-2
            (findf (lambda (c) (is-a? c state-memory-panel%)) 
                   (get-field widgets (get-field parent ip-2))))

(get-field points ip-1)
(get-field states ip-1)

(define act (send ctrl-panel-1 get-child 'activate))
(get-field state act)

(begin
  (imp1 #:dur 8 #:pitch 110 #:slope -4 #:dslope -8 #:beta 0.001  #:part circular-membrane-partials)
  (set! t1_brk #f)
  (t1))

(set! t1_brk #t)

(begin
  (imp1 #:dur 12.0 #:loud (db -20) #:pitch 110.0
        #:beta 0.01 #:part (rectangular-membrane-partials #:np 9 #:nq 9 #:Lx 1 #:Ly 1)
        #:slope -3 #:dslope -6 #:gliss 0
        #:azm 0.0 #:elev 0.0 #:dist 4)
  (set! t1_brk #f)
  (t1))

(begin
  (imp1 #:dur 22.0 #:loud (db -20) #:pitch 110.0
        #:beta 0.01 #:part (rectangular-membrane-partials #:np 19 #:nq 19 #:Lx 1 #:Ly 1)
        #:slope -3 #:dslope -6 #:gliss 0
        #:azm 0.0 #:elev 0.0 #:dist 4)
  (set! t1_brk #f)
  (t1))

(begin
  (imp1 #:dur 4.0 #:loud (db -20) #:pitch 110.0
        #:beta 0.01 #:part (rectangular-membrane-partials #:np 19 #:nq 19 #:Lx 1 #:Ly 1)
        #:slope -3 #:dslope -6 #:gliss 0
        #:azm 0.0 #:elev 0.0 #:dist 2)
  (set! t1_brk #t))

(let ((pitch (cent 0 110.0)))
  (imp1 #:dur 10 #:loud (db -27) #:pitch pitch #:slope -2 #:dslope -6 #:beta 0.01  #:part circular-membrane-partials)
  (imp1 #:dur 20 #:loud (db -27) #:pitch (* 0.5 pitch) #:slope -4 #:dslope -3 #:beta 0.02  #:part circular-membrane-partials)
  (imp1 #:dur 30 #:loud (db -27) #:pitch (* 0.25 pitch) #:slope -4 #:dslope -2.5 #:beta 0.05  #:part circular-membrane-partials)
  (set! t1_brk #f)
  (t1))

;;;................................................ Devices (pad, faders aso) ...

(define (ctrl-inject ctrl-panel param)
  (get-field ctrl-info ctrl-panel-1)

(define (cinfo-find ci-list name)
  (findf (lambda (ci) (eq? (cinfo-name ci) name)) ci-list))

(define (ctrl-inject ctrl-panel param label)
  (let ((cinfo (cinfo-find (get-field ctrl-info ctrl-panel) param)))
  (unless cinfo
    (error "No parameter: ~a found" param))
  (let ((mem (get-field ctrl-memory ctrl-panel))
        (idx (cinfo-index cinfo)))
    (event-add-method label
                      (lambda (evt v) 
                        (flvector-set! mem idx v)
                        ((get-field cmem->vmem ctrl-panel))
                        (send ctrl-panel reflect))))))

(ctrl-inject  ctrl-panel-1 'loud '/1/fader1)

;;;.................................................................... Tools ...

(require plums/base/fofs)
(fofs-set-hook fofs-print-hook)

(require plums/base/event)
(dp-event-hooks)
(dp-event-add-hook println)

(require plums/components/component)

;;;................................................................ profiling ...

(require profile)

(profile-thunk #:threads #t
               #:use-errortrace? #t
               (thunk (proc1 #:dur 5.0 #:pitch 110.0 #:break_t (const #f))))

(profile (proc1 #:dur 5.0 #:pitch 110.0 #:break_t (const #f)))

(profile-thunk #:threads #t #:delay 0.01 #:use-errortrace? #t
  (λ ()
   (define dur 15.0)
   (proc1 #:dur dur #:pitch 110.0 #:break_t (const #f))
  (sleep dur)))

(require profile/sampler)

(create-sampler (current-custodian) 0.02) 


(optimization-coach-profile)

(require plums/base/maestro)
maestro-thread
|#
