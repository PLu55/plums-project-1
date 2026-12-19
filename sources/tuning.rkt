#lang racket/base

(require racket/list
         ;racket/function
         plums/math/base
         ;plums/utilities
         ;plums/base/bpfun
         ;plums/timeline
         "keyboard.rkt"
         "scales.rkt"
         "../sound-models/bell.rkt"
         #;"../sound-models/remains.rkt")

;; Scale steps
(define steps '(0 2 4 5 7 9 11))
(define steps-2 (range 12))

(define scale-steps (scale->steps scale-1 steps))
(set! scale-steps (scale->steps scale-1 steps))
(set! scale-steps (scale->steps scale-1a steps))
(set! scale-steps (scale->steps scale-1b steps))

(define scale-2b '(231.4 459.24 599.16 792.56 827.11 921.31 1059.3)) ;Lx/Ly = 1
(set! scale-steps (scale->steps scale-2b steps))

(define (inst-1 key vel)
  (when (> vel 0.0)
    (define freq (key->freq key scale-steps 440.0))
    (when freq
      (bell1 #:dur1 30.0
             #:dur2 0.0
             #:loud (db -20)
             #:loud_part (db -15)
             #:slope -12.0
             #:dslope -12.0
             #:pitch freq
             #:dist 2.0
             #:k 40))))

;; Bind keys
#;(begin
    (for ([s steps])
      (for ([o '(12 24 36)])
        (send sampler bind-key (+ s o) inst-1))))

(bind-keys inst-1 steps 4 24)

(define (list-adjustments)
  (for/list ([val knobs]
             [step (scale->steps scale-1 steps)]
             #:when step)
    (- val 64)))


(module+ development
  (define f0 55.0)
  (define key-0 0)

  (define sm
    (λ (freq ampl)
      (bell1 #:dur1 30.0
             #:dur2 0.0
             #:loud (db -20)
             #:loud_part (db -15)
             #:slope -12.0
             #:dslope -12.0
             #:pitch freq
             #:dist 2.0
             #:k 40)))

  (define-syntax-rule (make-inst sm key-map f0)
    (λ (key vel)
      (when (> vel 0.0)
        (define freq (key->freq key key-map f0))
        (when freq
          (sm freq 0.0)))))

  (define inst (make-inst sm scale-steps f0))
  ;(inst 48 64)

  (define (proc #:dur dur
                #:pitch pitch
                ;#:velocity velocity
                #:break_t break_t)
    (bell1 #:dur1 dur
           #:dur2 0.0
           #:loud (db -20)
           #:loud_part (db -15)
           #:slope -12.0
           #:dslope -12.0
           #:pitch pitch
           #:dist 2.0
           #:k 40))

  ;(define keymap  key->freq
  (for/vector #:length 127 #:fill #f
              ([key (in-range 0 127)])
    (key->freq key scale-steps f0 key-0))
  #;(define smp (new sampler-sm-pitched% (sm-proc proc) (keymap keymap) (pattern key-pattern))))

#|
;;;................................................................. Problems ...
;;;
;;; * Extream latancy from keyboard
;;;
;;;..............................................................................

(require (submod "." development))

;;; tuning 1
;;; scale-1

(define adjustments '(0 3 -28 0 4 -7 3)) ; 230208 based on scale-1a

(define scale-1b (map + scale-1a adjustments))
scale-1

(define cents '(0 -8 -2 -3 3 -3 2))
(define cents2 '(0 -20 -9 -11 3 -13 2))

;        *    *
 '(0 -6 -6 -2 6 -13 2)
;;;
'(0 -6 -17 1 2 -13 2)

;    *  *   * *
 '(0 6 -12 16 4 -4 -14) ;;; **
 '(0 -2 -15 2 4 0 -9) ;;; ***
 '(0 -2 -12 2 4 0 -9) ;;; ***.
 '(0 -2 -14 18 5 -3 -8)
 '(0 -2 -9 10 13 -3 -8)
'(0 -2 -10 10 7 -3 -8)

;231213-01
'(0 -10 -25 5 0 -8 -4)
'(0 -30 -25 15 0 -12 -10) ;;; ****

;; 251127-01
'(0 0 -15 0 -5 0 22)

(define adjusted-scale-1
  (for/list ((s scale-1)
     (a cents))

(define scale-1a (map + scale-1 (list-adjustments)))

|#
