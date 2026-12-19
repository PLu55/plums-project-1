#lang racket/base

(provide (all-defined-out))

(require racket/function
         plums/base
         plums/base/bpfun
         plums/math
         plums/random/random
         plums/sound-model
         plums/sound-model/repository/partials
         plums/sound-model/repository/iteration)



(define (rational-partials/list ratio n (f0 1))
  (for/list ((i (in-range n)))
    (* f0 (add1 (* i (sub1 ratio))))))

(define (i3 f r #:dur (dur 5) #:azm (azm 0.0) #:loud (loud (db -35)) #:slope (slope -6))
  (iter3 #:dur dur #:loud loud #:pitch f #:slope slope
         #:pdur 1.5 #:density 400 #:ratio r  #:azm azm))

;;;.............................................. Rational overtone structure ...
;;;
;;;  f0 * k r
;;;

(module+ examples
  (define range_ 2.0)
  (define ratio 13/7)

  (fquant (ran:log2 1.0 range_) 1.0 ratio)

  ;;; Rational partials are a series of harmonics with a rational
  ;;; relationship. It can be viewed a taking a cut out of the harmonic
  ;;; series. The ratio is the relation between the first and the second
  ;;; partial. A ratio of 2 gives the harmonic series. A ratio of 6/5
  ;;; gives a cut from the the harmonic series starting from the fifth
  ;;; partial. A ratio of 7/5 gives every second partial starting from
  ;;; the fifth. The denominator d of the fraction defines where to
  ;;; start and the numerator n defines the which harmonic to take as
  ;;; the next partial. The ratio should always be greater then 1.
  ;;;
  ;;; (rational-partials ratio count)
  ;;;
  ;;; Returns a list with count number of patials where ratio is the
  ;;; relation between the first and the second partial in the returned
  ;;; series.
  ;;;
  ;;; Take n values from the harmonic series.
  ;;; (rational-partials 2 n)
  ;;;
  ;;; https://en.wikipedia.org/wiki/Combination_tone
  ;;; f2 - f1 and 2f1 - f2, 3f1 -2f2 ... f1-k(f2-f1)
  ;;;
  ;;; 833 cents scale ???

  (rational-partials/list 2 10)

  ;;; Take 10 partials from a harmonic series starting at
  ;;; the fifth harmonic
  (rational-partials/list 6/5 10)

  ;;; Take 10 partials from a harmonic series every second starting at
  ;;; the fifth
  (rational-partials/list 7/5 10)

  (- 616 440)
  ;;;
  (rational-partials/list 7/5 10 (* 88 5))
  (rational-partials/list 8/6 10 (* 88 6))
  (rational-partials/list 6/5 10 (* 88 5))

  (rational-partials/list 2 10 88)
  (map (curry * 5)(rational-partials/list 7/5 10))

  (define f0 (/ 440.0 5))
  (rational-partials/list 2 20  f0)

  (rational-partials/list 7/5 10 (* f0 5))
  (rational-partials/list 8/7 10 (* f0 7))

  ;;;  f0 * (i * (r - 1) + 1)
  (define (i3 f r #:dur (dur 5.0) #:azm (azm 0.0) #:loud (loud (db -40)) #:slope (slope -6))
    (iter3 #:dur dur #:loud loud #:pitch f #:slope slope
           #:pdur 1.5 #:density 400 #:ratio r  #:azm azm))

)

#|
(plums-init #:except '(open-stage-control))

(cent -4800 440.0)
(define f0 27.5)
(i3 f0 2.0)

(define (i3.1 n d #:azm (azm 0.0)(f f0))
(i3 (* f d) (/ n d) #:azm azm))

(i3.1 7 5 #:azm -1.0)
(i3.1 8 6 #:azm 1.0)
(i3.1 6 5)

(i3.1 8 5 #:azm -1.0)
(i3.1 9 6 #:azm 1.0)
(i3.1 6 5)
(i3.1 3 2)


|#
