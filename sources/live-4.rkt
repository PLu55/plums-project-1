#lang plums/base

;;; Work in progress!
;;; This implements the controlling of third order sound models.
;;;
;;; Ideas:
;;; ======
;;;
;;; Second level model has range parameters for pitch, dist and azm,
;;; first level defineds where the range starts.

(require racket/class
         ;plums/base
         ;plums/components/component
         (except-in plums/gui alpha-keys)
         plums/gui/ostac/ostac
         plums/gui/ostac/surface
         plums/midi/midi-keys
         "../sound-models/rw-3a.rkt")

;;;............................................................ Initalization ...

(define project-path (plums-path 'proj))

(set-all-keys-color! 'magenta)

(surface-data-directory  (build-path (plums-path 'proj) "data"))

;;;................................................................... Scales ...

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define fref-1 110.0)
(define fref-2 55.0)

;;;.................................................................. Surface ...

(define root-1 (new root% (name 'root)))

(define surface-1
  (new surface%
       (name 'tab-1)
       (parent root-1)
       (project-path (plums-path 'proj))
       (sound-model rw-m3ap)
       (midi-channel 1)
       (keymap (make-keymap midi-keys-set-1 scale-1 fref-1))))

(define surface-2
  (new surface%
       (name 'tab-2)
       (parent root-1)
       (project-path (plums-path 'proj))
       (sound-model rw-m3ap)
       (midi-channel 2)
       (keymap (make-keymap midi-keys-set-1 scale-1 fref-1))))

(ostac-start-and-load root-1)

#|
;;; What we like to achive here is a RW structure controlling another
;;; RW structure

(define (~f v (precision 3))
  (~r #:precision precision v))

(def-sound-model-connection (proc1 #:dur (dur +inf.0)
                                   #:f0 f0
                                   #:break_t break
                                   #:model-2 model-2)
  rw-m3a ctrl-state-1)

(def-sound-model-connection (proc2 #:dur (dur +inf.0)
                                   #:f0 f0
                                   #:break_t break
                                   #:model-2 model-2)
  rw-m3a ctrl-state-2)

(define (sm1 pitch break)
  (proc1 #:dur +inf.0
         #:f0 pitch
         #:break_t break
         #:model-2 (λ (pdur loud f0 pitch p-range dist azm betar t)
                   #;(printf "pdur: ~a loud ~a f0 ~a  pitch ~a dist ~a azm ~a betar ~a~n"
                             (~f pdur) (~f loud) (~f f0) (~f pitch) (~f dist) (~f azm)
                             (~f betar))
                   (rm2a #:dur pdur
                         #:loud loud
                         #:dist dist
                         #:azm azm
                         #:beta betar
                         #:pitch f0
                         #:ratio pitch
                         #:range p-range
                         #:n 1))))

(define (sm2 pitch break)
  (proc2 #:dur +inf.0
         #:f0 pitch
         #:break_t break
         #:model-2 (λ (pdur loud f0 pitch p-range dist azm betar t)
                   #;(printf "pdur: ~a loud ~a f0 ~a  pitch ~a dist ~a azm ~a betar ~a~n"
                             (~f pdur) (~f loud) (~f f0) (~f pitch) (~f dist) (~f azm)
                             (~f betar))
                   (rm2a #:dur pdur
                         #:loud loud
                         #:dist dist
                         #:azm azm
                         #:beta betar
                         #:pitch f0
                         #:ratio pitch
                         #:range p-range
                         #:n 1))))

;;; (define brk1 #f)
;;; (set! brk1 #t)
;;; (set! brk1 #f)
;;;
;;; (sm1 440.0  (λ () brk1))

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

(sampler-bind-key-sets sampler-1 sm1 key-sets-1 scale-1 55.0)

(sampler-bind-key-sets sampler-2 sm2 key-sets-1 scale-1 27.5)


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

#;(send keyhandler-1 bind-key #\1
      (lambda (state)
        (printf "tab-1 state: ~a~n" state)
        (when (= state 1)
          (osc-send #:port (config 'open-stage-control 'port) '/root 1)
          (send keyhandler-2 reflect-key-state)))
      1)

#;(send keyhandler-2 bind-key #\1
      (lambda (state)
        (printf "tab-2 state: ~a~n" state)
        (when (= state 1)
          (osc-send #:port (config 'open-stage-control 'port) '/root 0)
          (send keyhandler-1 reflect-key-state)))
      1)
|#

#|
;;;................................................................... Tools ...

(require plums/base/event)

(dp-event-hook-set! println)
(dp-event-hook-set!)

(send keyhandler-1 dump-action-table)
 (dp-event-dispatch-table)

(define break #f)
(set! break #f)
(set! break #t)

((curry t1-t ctrl-state-1) 110 (thunk break))


(define-values (v kws)(procedure-keywords rw-m3))

(require racket/string
         plums/base/iteration)
(for/max ((kw kws))
  (string-length (car (string-split (keyword->string kw) "_"))))

(def-sound-model name arg ... body ...)

arg: var kw-arg
kw-arg: id [behavior] [default-expr]
behavior: [type] [domain]
type: (and/c keyword (or/c #:single #:range


if id has suffix "_t" it's a function of time, a behavior

(define sexp
  '(rw-m3a #:dur +inf.0
         ;#:n 1
         #:break_t breaker
         #:pdur_t  (behavior ctrl-state pdur)
         #:loud_t (compose1 db (behavior ctrl-state loud))
         #:f0_t (const pitch)

         #;#:partials #;(partial-sieve
                     (rectangular-membrane-partials
                      #:np 200 #:nq 200 #:Lx 1 #:Ly 1)
                     pitch 10)
         ;#:partial-dur_t (behavior ctrl-state pdur)
         ;#:partial-range_t (behavior ctrl-state pitch-range)
         #:betar_t (behavior ctrl-state attack)
         #:density_t (behavior ctrl-state density)

         #:pitch-start ((behavior ctrl-state pitch-start) 0.0)
         #:pitch-H ((behavior ctrl-state pitch-H) 0.0)
         #:pitch-low_t (behavior ctrl-state pitch 0)
         #:pitch-high_t (behavior ctrl-state pitch 1)
         #:pitch-speed_t (behavior ctrl-state pitch-speed)

         #:azm-start ((behavior ctrl-state azm-start) 0.0)
         #:azm-H ((behavior ctrl-state azm-H) 0.0)
         #:azm-center_t (behavior ctrl-state azm-cent)
         #:azm-range_t (behavior ctrl-state azm-range)
         #:azm-speed_t (behavior ctrl-state azm-speed)
         #:azm-circular? #f

         #:dist-start ((behavior ctrl-state dist-start) 0.0)
         #:dist-H ((behavior ctrl-state dist-H) 0.0)
         #:dist-warp ((behavior ctrl-state dist-warp) 0.0)
         #:dist-low_t (behavior ctrl-state dist 0)
         #:dist-high_t (behavior ctrl-state dist 1)
         #:dist-speed_t (behavior ctrl-state dist-speed)

         #:pdur-2_t  (behavior ctrl-state pdur-2)
         #:density-2_t (behavior ctrl-state density-2)
         #:betar-2_t (behavior ctrl-state attack-2)

         #:pitch-H-2 ((behavior ctrl-state pitch-H-2) 0.0)
         #:pitch-warp-2 ((behavior ctrl-state pitch-warp-2) 0.0)
         #:pitch-low-2_t (behavior ctrl-state pitch-2 0)
         #:pitch-high-2_t (behavior ctrl-state pitch-2 1)
         #:pitch-speed-2_t (behavior ctrl-state pitch-speed-2)
         #:pitch-range-2_t (behavior ctrl-state pitch-range-2)

         #:azm-center-2_t (behavior ctrl-state azm-center-2)
         #:azm-range-2_t (behavior ctrl-state azm-range-2)
         #:azm-H-2 ((behavior ctrl-state azm-H-2) 0.0)
         #:azm-speed-2_t (behavior ctrl-state azm-speed-2)

         #:dist-low-2_t (behavior ctrl-state dist-2 0)
         #:dist-high-2_t (behavior ctrl-state dist-2 1)
         #:dist-H-2 ((behavior ctrl-state dist-H-2) 0.0)
         #:dist-speed-2_t (behavior ctrl-state dist-speed-2)
         #:dist-warp-2 ((behavior ctrl-state dist-warp-2) 0.0)

         ))
(extract-kw sexp)
|#
