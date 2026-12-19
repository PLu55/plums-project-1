#lang plums/base

(provide (all-defined-out))

(require racket/class
         plums/components/component
         plums/midi/sampler
         plums/midi
         plums/math/base
         plums/base/event
         plums/device/vi49)

(component-start 'm2o)

;; Set which midi keyboard to use
(define midi-device vi49)
;(get-field device-name vi49)
(define device-name "vi49")

;; Make sure midi keyboard is avalible
(unless (midi-port-find device-name)
  (error 'keyboard "Can't load \"keyboard.rkt\", midi port ~a not found" device-name))

(define knob-0 (get-field knob-begin midi-device))

;; Regexp pattern for event hooks.
(define knob-pattern (midi-pattern-expand (format "/midi/#<~a>/[1-9]+/control_change" device-name)))
(define key-pattern (midi-pattern-expand (format "/midi/#<~a>/[1-9]+/note_(on|off)$" device-name)))

;; Create a midi sampler
(define sampler (new sampler% (pattern key-pattern)))

;; Store knob data.
(define knobs (make-vector 12 64))

;; Refs
(define f0 440.0)
(define key-0 48)

(define (scale->steps scale steps)
  (define v (make-vector 12 #f))
  (for ([sc scale]
        [st steps])
    (vector-set! v st sc))
  v)

;;; octave with max 12 keys
(define (key->freq key scale-steps (fref f0) (key-ref key-0))
  (define step (- key key-ref))
  (define scale-step (modulo step 12))
  (define oct_ (quotient step 12))
  (define oct
    (cond
      [(and (negative? step) (zero? scale-step)) oct_]
      [(negative? step) (sub1 oct_)]
      [else oct_]))
  (define cents (+ (vector-ref scale-steps scale-step) (- (vector-ref knobs scale-step) 64)))
  ;(printf "step: ~a scale-step: ~a oct: ~a cents: ~a~n" step scale-step oct cents)
  (cond
    [cents (* (cent cents fref) (expt 2 oct))]
    [else #f]))

;; This does not make any sense, the frequency is determined
;; Instrument is a procedure with two arguments, key and velocity.
(define (bind-keys instrument scale-steps (n-octaves 1) (key-0 0))
  (define oct-key (in-range key-0 (+ key-0 88) 12))
  (for ([s scale-steps])
    (for ([o oct-key]
          [i (in-range (add1 n-octaves))])
      (send sampler bind-key (+ s o) instrument))))

(define (bind-keys2 instrument scale-steps (n-octaves 1) (key-0 0))
  (define oct-key (in-range key-0 (+ key-0 88) 12))
  (for ([s scale-steps])
    (for ([o oct-key]
          [i (in-range (add1 n-octaves))])
      (send sampler bind-key (+ s o) instrument))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Knob handling
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Make a hook procedure that is triggered if the event label match
;; the given pattern. In this case react on knobs.
(define (make-hook pat-str)
  (define pat (midi-pattern-expand pat-str))
  (unless pat
    (error 'make-hook "illegal pat-str: ~a" pat-str))
  (λ (e)
    (when (regexp-match pat (symbol->string (dp-event-label e)))
      (vector-set! knobs (- (car (dp-event-args e)) knob-0) (cadr (dp-event-args e))))))

;; Add hook for handling knobs
(dp-event-add-hook (make-hook knob-pattern))
