#lang racket

(require math/number-theory
         (except-in plums/base permutations)
         plums/math
         plums/tools/dissonance
         plums/timeline
         plums/sound-model/repository/partials
         plums/sound-model/repository/iteration
         plums/wb/wb-random-walk-2
         ;plums/wb/wb_random_walk_1
         ;plums/wb/wb-markov-1
         )

(define (make-scale f0
                    ratio
                    #:n-part (n-part 5)
                    #:slope (slope -6))
  (cons 0.0 (find-scale (make-spectra (rational-partials ratio n-part) slope f0))))

(define (scale-combinations n (m 2))
  (reverse (combinations (reverse (build-list n values)) m)))

(define (i3 f r #:dur (dur 5) #:azm (azm 0.0) #:loud (loud (db -35)) #:slope (slope -6))
  (iter3 #:dur dur #:loud loud #:pitch f #:slope slope
         #:pdur 1.5 #:density 400 #:ratio r  #:azm azm))

(define (i3q f r #:dur (dur 5) #:azm (azm 0.0) #:loud (loud (db -35)) #:slope (slope -6))
  (λ ()
    (iter3 #:dur dur #:loud loud #:pitch f #:slope slope
           #:pdur 1.5 #:density 400 #:ratio r  #:azm azm)))

(define (scale-combind scale f0 ratio (n 2) #:dur (dur 1.0) #:pause (pause 1.0))
  (define vec (list->vector scale))
  (for/fold ((tls #f))
            ((e (reverse (scale-combinations (length scale) n))))
    (define par_
      (for/fold ((tlp #f))
                ((p e)
                 (az (if (= n 1) '(0.0) (linspace (/ pi 2.0)(- (/ pi 2.0)) (add1 n)))))
        (printf "p = ~a~n" p)
        (define leaf_ (leaf* (+ dur pause)
                            (i3 (cent (vector-ref vec p) f0)
                                ratio
                                #:dur dur
                                #:azm az)))
        (if tlp
            (make-tl-par leaf_ tlp)
            leaf_)))
    (if tls
        (seq par_ tls)
        par_)))

;;; Computes relation in an overtone structure

(define (overtone-struct d b r)
  (list (/ (+ r d) d) (/ (+ r b) (+ d r))))

(define (overtone-struct/txt d b r)
  (format "(* f0 ~a/~a) ~a/~a" (+ r d) d (+ r b) (+ d r)))

#|
(plums-init #:except '(open-stage-control #:verbosity VERBOSITY-LOW))



(define (scale-combinations n (m 2))
  (reverse (combinations (reverse (build-list n values)) m)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Spectral combinations using dissonance theory
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(find-scale (make-spectra (rational-partials 9/5 5) -6 440))

(binomial 8 3)

(stream->list (linspace (/ pi 2.0)(- (/ pi 2.0)) 3))

(scale-combinations 8 2)

(tl-run
 (let ((f0 220))
   (seq (par (leaf* 2 (i3 #:dur 2. f0 9/5))
             (leaf* 2 (i3 #:dur 2. (cent 359.0 f0) 9/5))))))

(tl-run (scale-combind (make-scale 440 9/5) 110 9/5 2 #:dur 0.5 #:pause 0.5))
(tl-run (scale-combind (make-scale 220 9/5) 220 11/5 2 #:dur 0.5 #:pause 0.5))
(tl-run (scale-combind (make-scale 220 13/7) 220 13/7 2 #:dur 0.5 #:pause 0.5))

(tl-run (scale-combind (make-scale 440 8/5) 110 9/5 2 #:dur 0.25 #:pause 0.25))
(tl-run (scale-combind (make-scale 440 8/5) 55 9/5 2 #:dur 0.25 #:pause 0.25))
(tl-run (scale-combind (make-scale 440 8/5) 220 9/5 2 #:dur 0.25 #:pause 0.25))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Spectral combinations using common overtone series
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(list-ref (rational-partials 2/1 22 22) 21)



(for ((i (in-range 22)))
  (displayln (overtone-struct/txt 7 13 i)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define f0 440.0)
(i3 #:dur 2.0 f0 9/5)
(i3 #:dur 2.0 (* f0 6/5) 10/6)
(i3 #:dur 2.0 (* f0 7/5) 11/7)
(i3 #:dur 2.0 (* f0 2) 9/5)

(i3 #:dur 20 #:loud (db -40) #:slope -3 (* f0 1/7) 2/1)

(for ((i (in-range 22)))

(for ((i (in-range 23)))
  (printf
   "(define s~a (i3q #:dur 2 ~a))~n" i (overtone-struct/txt 7 13 i)))

(begin
  (define s0 (i3q #:dur 2.0 (* f0 7/7) 13/7))
  (define s1 (i3q #:dur 2.0 (* f0 8/7) 14/8))
  (define s2 (i3q #:dur 2.0 (* f0 9/7) 15/9))
  (define s3 (i3q #:dur 2.0 (* f0 10/7) 16/10))
  (define s4 (i3q #:dur 2.0 (* f0 11/7) 17/11))
  (define s5 (i3q #:dur 2.0 (* f0 12/7) 18/12))
  (define s6 (i3q #:dur 2.0 (* f0 13/7) 19/13))
  (define s7 (i3q #:dur 2.0 (* f0 14/7) 20/14))
  (define s8 (i3q #:dur 2.0 (* f0 15/7) 21/15))
  (define s9 (i3q #:dur 2.0 (* f0 16/7) 22/16))
  (define s10 (i3q #:dur 2.0 (* f0 17/7) 23/17))
  (define s11 (i3q #:dur 2.0 (* f0 18/7) 24/18))
  (define s12 (i3q #:dur 2.0 (* f0 19/7) 25/19))
  (define s13 (i3q #:dur 2.0 (* f0 20/7) 26/20))
  (define s14 (i3q #:dur 2.0 (* f0 21/7) 27/21))
  (define s15 (i3q #:dur 2.0 (* f0 22/7) 28/22))
  (define s16 (i3q #:dur 2.0 (* f0 23/7) 29/23))
  (define s17 (i3q #:dur 2.0 (* f0 24/7) 30/24))
  (define s18 (i3q #:dur 2.0 (* f0 25/7) 31/25))
  (define s19 (i3q #:dur 2.0 (* f0 26/7) 32/26))
  (define s20 (i3q #:dur 2.0 (* f0 27/7) 33/27))
  (define s21 (i3q #:dur 2.0 (* f0 28/7) 34/28))
  (define s22 (i3q #:dur 2.0 (* f0 29/7) 35/29))
  )

(tl-run
 (seq (leaf* 2 (s0))
      (leaf* 2 (s6))
      (leaf* 2 (s12))))

(tl-run
 (seq (leaf* 2 (s1))
      (leaf* 2 (s7))
      (leaf* 2 (s13))))

(tl-run
 (seq (leaf* 2 (s2))
      (leaf* 2 (s8))
      (leaf* 2 (s14))))

(tl-run
 (seq (leaf* 2 (s3))
      (leaf* 2 (s9))
      (leaf* 2 (s15))))

(tl-run
 (seq (leaf* 2 (s4))
      (leaf* 2 (s10))
      (leaf* 2 (s16))))

(tl-run
 (seq (leaf* 2 (s5))
      (leaf* 2 (s11))
      (leaf* 2 (s17))))

(tl-run
 (seq (leaf* 2 (s6))
      (leaf* 2 (s12))
      (leaf* 2 (s18))))

(tl-run
 (par (leaf* 2 (s0))
      (leaf* 2 (s6))
      (leaf* 2 (s12))))

(tl-run
 (par (leaf* 2 (s1))
      (leaf* 2 (s7))
      (leaf* 2 (s13))))

(tl-run
 (par (leaf* 2 (s2))
      (leaf* 2 (s8))
      (leaf* 2 (s14))))

(tl-run
 (par
  (seq (leaf* 2 (s1))
           (leaf* 2 (s7))
           (leaf* 2 (s13)))
  (seq (leaf* 2 (s2))
       (leaf* 2 (s8))
       (leaf* 2 (s14)))))

(tl-run
 (par
  (seq (leaf* 2 (s1))
       (leaf* 2 (s7))
       (leaf* 2 (s13)))
  (seq (leaf* 2 (s3))
       (leaf* 2 (s9))
       (leaf* 2 (s15)))))

(tl-run
 (par
  (seq (leaf* 2 (s1))
       (leaf* 2 (s7))
       (leaf* 2 (s13)))
  (seq (leaf* 2 (s4))
       (leaf* 2 (s10))
       (leaf* 2 (s16)))))

;;;..............................................................................

(require plums/wb/wb-random-walk-3
         "wb-transform-rw5c-rw6.rkt")

; ***
(let ((f0 220)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.5) #:density_t (const 40)
        #:pitch f0
        #:pitch-range_t (const 8)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0)))

;;; Is using fractal bownian motion (fbm) instead of the old
;;; ran:random-walk which is deprecated, speed parameter are
;;; somewhat different, it depends on density as fbm depends on
;;; time while the old ran:random-walk rather depends on how
;;; often it's called as the std parameter is per call, not in time.
(let ((f0 220)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)
  (rw6  #:n 2
        #:dur dur
        #:loud_t (const (db -25))
        #:partial-dur_t (const 0.5)
        #:density_t (const 40)
        #:pitch f0
        #:pitch-H 0.5
        #:pitch-high_t (const 8)
        #:pitch-speed_t (const 0.5)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-H 0.5
        #:azm-speed_t (const 1.0)
        #:azm-low_t (const (- pi))
        #:azm-high_t (const pi)
        #:azm-circular? #t
        #:dist-H 0.5
        #:dist-speed_t (const 10.0)
        #:dist-start 20.0
        #:dist-warp -0.1
        #:dist-low_t (const 1.0)
        #:dist-high_t (const 6.0)))

(define (foo f0 dur)
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)
  (rw6  #:n 2
        #:dur dur
        #:loud_t (const (db -30))
        #:partial-dur_t (const 0.5)
        #:density_t (const 40)
        #:pitch f0
        #:pitch-H 0.75
        #:pitch-low_t (const 2)
        #:pitch-high_t (const 8)
        #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-H 0.75
        #:azm-speed_t (const 1.0)
        #:azm-low_t (const (- pi))
        #:azm-high_t (const pi)
        #:azm-circular? #t
        #:dist-H 0.75
        #:dist-speed_t (const 10.0)
        #:dist-start 20.0
        #:dist-warp -0.1
        #:dist-low_t (const 1.0)
        #:dist-high_t (const 6.0)))

(foo 55. 20.)
(foo 110. 20.)
(foo 165. 20.)
(foo 220. 20.)
(foo 330. 20.)
(foo 440. 20.)



(let ((f0 220)
      (dur 5.0))
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 1 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const 1.) #:density_t (const 40)
        #:pitch f0 #:ratio 8/7
        #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 6.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0)))

(let ((f0 440)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -35) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.5) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0)))

(let ((f0 220)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -35) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.25) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0)))

(let ((f0 220)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.0) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0)))


(let ((f0 220)
      (dur 30.0))
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 1 #:dur dur #:loud_t (const (db -30)) #:pdur_t (bpfun/exp (0.0 4.0)(30.0  0.2)) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 6)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-speed_t (const 0.5)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0)))

(let ((f0 440)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (bpfun/exp (0.0 1.0)(20.0  0.1)) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0)))

(let ((f0 330)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -38) #:slope -4 (* f0 1/7) 2/1)

(rw6 #:n 2
     #:dur dur
     #:loud_t (const (db -25))
     #:partial-dur_t (bpfun/exp (0.0 1.0) (20.0 0.1))
     #:density_t (const 40)
     #:pitch f0
     #:pitch-low_t (const 1.0)
     #:pitch-high_t (const 4.0)
     #:pitch-H 0.75
     #:pitch-speed_t (const 1.0)
     #:partial-range_t (const 2.0)
     #:ratio 8/7
     #:azm-H 0.75
     #:azm-speed_t (const 1.0)
     #:azm-low_t (const (- pi))
     #:azm-high_t (const pi)
     #:azm-circular? #t
     #:dist-H 0.75
     #:dist-speed_t (const 10.0)
     #:dist-start 20.0
     #:dist-warp -0.1
     #:dist-low_t (const 1.0)
     #:dist-high_t (const 6.0)))

(transform-rw5c->rw6/txt
  '(rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (bpfun/exp (0.0 1.0)(20.0  0.1)) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 8/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(let ((f0 440)
      (dur 20.0))
  (i3 #:dur dur #:loud (db -35) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.5) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 13/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0)))

(let ((f0 440)
      (dur 10.0))
  (i3 #:dur dur #:loud (db -35) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.5) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 13/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
)

(let ((f0 440)
      (dur 10.0))
  (i3 #:dur dur #:loud (db -35) #:slope -4 (* f0 1/7) 2/1)
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.5) #:density_t (const 40)
        #:pitch (* f0 8/7) #:ratio 14/8
        #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
)

(let ((f0 440)
      (dur 10.0))
   (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.5) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 13/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 0.5) #:density_t (const 40)
        #:pitch (* f0 8/7) #:ratio 14/8
        #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
)

(let ((f0 440)
      (dur 10.0))
   (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 13/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 9/7) #:ratio 15/9
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
)

(let ((f0 440)
      (dur 10.0))
   (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch f0 #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0) #:ratio 13/7
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
  (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 10/7) #:ratio 16/10
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
)
(define dur 5)


(define (rws1 #:f0 (f0 220) #:dur (dur 5.0) #:ra1 (ra1 1) #:ra2 (ra2 1))

   (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 1/7) #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 12.0) #:ratio 2/1
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))

   (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 20)
        #:pitch (* f0 (/ (+ ra1 7) 7)) #:ratio (/ (+ ra1 1) /7)
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))

  (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 20)
        #:pitch (* f0 10/7) #:ratio 16/10
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
)

(let ((f0 220)
      (dur 10.0)
      (r1 (overtone-struct 7 13 1))
      (r2 (overtone-struct 7 13 4)))

   (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 1/7) #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 12.0) #:ratio 2/1
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))

   (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 20)
        #:pitch (* f0 (first r1)) #:ratio (second r1)
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))

  (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 20)
        #:pitch (* f0 (first r2)) #:ratio (second r2)
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 10.0))
)

;* 1 9

; 5 7
(let ((f0 220)
      (dur 3.0)
      (r1 (overtone-struct 7 13 6))
      (r2 (overtone-struct 7 13 9)))

   (rw5c 2 #:dur dur #:loud_t (const (db -25)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 1/7) #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 12.0) #:ratio 2/1
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 2.0))

   (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .75) #:density_t (const 40)
        #:pitch (* f0 (first r1)) #:ratio (second r1)
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 2.0))

  (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .75) #:density_t (const 40)
        #:pitch (* f0 (first r2)) #:ratio (second r2)
        #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 2.0))
)

(let ((f0 220)
      (dur 3.0)
      (r1 (overtone-struct 7 13 2))
      (r2 (overtone-struct 7 13 5)))

   (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 1/7) #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 12.0) #:ratio 2/1
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0))

   (rw5c 1 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 40)
        #:pitch (* f0 (first r1)) #:ratio (second r1)
        #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0))

  (rw5c 1 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 40)
        #:pitch (* f0 (first r2)) #:ratio (second r2)
        #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 6.0))
)

;;; random selection of partial sets
(let ((f0 220)
      (tdur 20.0)
      (dur 3))
   (rw5c 2 #:dur (+ tdur dur) #:loud_t (const (db -50)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 1/7) #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 12.0) #:ratio 2/1
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 6.0) #:distulim_t (const 1.0))
  (for/time (t tdur)
            ((r1 (overtone-struct 7 13 (random 1 8)))
             (r2 (overtone-struct 7 13 (random 5 12)))
             (r3 (overtone-struct 7 13 (random 9 17))))
            (rw5c 1 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const 1.) #:density_t (const 40)
                  #:pitch (* f0 (first r1)) #:ratio (second r1)
                  #:pitch-range_t (const 4)  #:pitch-speed_t (const 0.75)
                  #:partial-range_t (const 2.0)
                  #:azm-speed_t (const 1.0)
                  #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
                  #:azm-circular? #t
                  #:diststd_t (const 10.0)
                  #:dist-start 6.0
                  #:distwarp -0.1
                  #:distllim_t (const 1.0) #:distulim_t (const 6.0))
            (rw5c 1 #:dur dur #:loud_t (const (db -32)) #:pdur_t (const 1.) #:density_t (const 40)
                  #:pitch (* f0 (first r2)) #:ratio (second r2)
                  #:pitch-range_t (const 4)  #:pitch-speed_t (const .75)
                  #:partial-range_t (const 2.0)
                  #:azm-speed_t (const 1.0)
                  #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
                  #:azm-circular? #t
                  #:diststd_t (const 10.0)
                  #:dist-start 6.0
                  #:distwarp -0.1
                  #:distllim_t (const 1.0) #:distulim_t (const 6.0))
            (rw5c 1 #:dur dur #:loud_t (const (db -35)) #:pdur_t (const 1.) #:density_t (const 40)
                  #:pitch (* f0 (first r3)) #:ratio (second r3)
                  #:pitch-range_t (const 4)  #:pitch-speed_t (const .75)
                  #:partial-range_t (const 2.0)
                  #:azm-speed_t (const 1.0)
                  #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
                  #:azm-circular? #t
                  #:diststd_t (const 10.0)
                  #:dist-start 6.0
                  #:distwarp -0.1
                  #:distllim_t (const 1.0) #:distulim_t (const 6.0))
            (delay dur)))


(let ((f0 220)
      (dur 3.0)
      (r1 (overtone-struct 7 13 4))
      (r2 (overtone-struct 7 13 7)))

   (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const 1.5) #:density_t (const 40)
        #:pitch (* f0 1/7) #:pitch-range_t (const 2)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 12.0) #:ratio 2/1
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 2.0))

   (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 80)
        #:pitch (* f0 (first r1)) #:ratio (second r1)
        #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 2.0))

  (rw5c 2 #:dur dur #:loud_t (const (db -30)) #:pdur_t (const .5) #:density_t (const 80)
        #:pitch (* f0 (first r2)) #:ratio (second r2)
        #:pitch-range_t (const 4)  #:pitch-speed_t (const 1.0)
        #:partial-range_t (const 2.0)
        #:azm-speed_t (const 1.0)
        #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
        #:azm-circular? #t
        #:diststd_t (const 10.0)
        #:dist-start 20.0
        #:distwarp -0.1
        #:distllim_t (const 1.0) #:distulim_t (const 2.0))
)

(i3 #:dur 20 #:loud (db -35) #:slope -4 (* f0 1/7) 2/1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Structure 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define f0 220)

(tl-run
 (par
  (leaf* 55
        (iter10 #:dur 60.0 #:pitch (* f0 1/7) #:ratio 2/1 #:rf_t (const 1.0)
                #:loud_t (bpfun/exp(35.0 (db -35))(46.0 (db -58))(50.0 (db -78))(55.0 (db -100)))
                #:partial-range_t (const 20.0) #:slope -4 #:pdur_t (const 1.5)
                #:dist_t (bpfun/exp (25. 1.0)(40. 20.0))))
  (leaf* 60
        (rw5c 2 #:dur 60.0 #:loud_t (const (db -30))
              #:pitch f0 #:pitch-range_t (const 6)
              #:pitch-speed_t (const 1.0)
              #:pdur_t (bpfun/exp (0.0 4.0)(44.0  0.2)(50.0  0.03))
              #:density_t  (bpfun/exp (50.0 40.0)(60.0  0.2))
              #:partial-range_t (const 2.0) #:ratio 8/7
              #:azm-speed_t (const 1.)
              #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
              #:azm-circular? #t
              #:diststd_t (const 10.0)
              #:dist-start 20.0
              #:distwarp -0.1
              #:distllim_t (const 1.0)
              #:distulim_t (const 5.0)))))

;;; ***
;;; 85 dBA at the begining
(let ((f0 220.0))
  (tl-run
   (par
    (leaf* 55
          (iter10 #:dur 60 #:pitch (* f0 1/7) #:ratio 2/1 #:rf_t (const 1.0)
                  #:loud_t (bpfun/exp (43.0 (db -35))(48.0 (db -58))(52.0 (db -78))(55.0 (db -100)))
                  #:partial-range_t (const 20.0) #:slope -4 #:pdur_t (const 1.5)
                  #:dist_t (bpfun/exp (25. 1.0)(40. 20.0))))
    (leaf* 60
          (rw5c 2 #:dur 60 #:loud_t (const (db -30))
                #:pitch f0 #:pitch-range_t (const 6)
                #:pitch-speed_t (const 1.0)
                #:pdur_t (bpfun/exp (0.0 4.0)(44.0  0.2)(50.0  0.1))
                #:density_t  (bpfun/exp (55.0 40.0)(60.0  0.2))
                #:partial-range_t (const 2.0) #:ratio 8/7
                #:azm-speed_t (const 1.)
                #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
                #:azm-circular? #t
                #:diststd_t (const 10.0)
                #:dist-start 20.0
                #:distwarp -0.1
                #:distllim_t (const 1.0)
                #:distulim_t (const 5.0)))
    (seq
     (pause 45)
     (leaf* 50
           (rw5c 4 #:dur 50
                 #:loud_t (bpfun/exp (0.0 (db -35))(10.0 (db -25))(30  (db -25))(50.0 (db -36)))
                 #:pitch f0 #:pitch-range_t (bpfun/exp (0.0 6.0) (20.0 18.0)(45.0 6))
                 #:pitch-speed_t (const 1.0)
                 #:pdur_t (bpfun/exp (20.0 0.1)(30.0 0.03))
                 #:density_t  (bpfun/exp (0.0 0.1)(10.0 40.0)(20.0 40.0)(30. 40.)(45. 0.1))
                 #:partial-range_t (const 2.0) #:ratio 8/7
                 #:azm-speed_t (const 1.)
                 #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
                 #:azm-circular? #t
                 #:diststd_t (bpfun/exp (0.0 1.0) (10.0 20.0))
                 #:dist-start 40.0
                 #:distwarp -0.1
                 #:distllim_t (const 1.0)
                 #:distulim_t (bpfun/exp (0.0 40.0) (10.0 20.0))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Structure 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(rw5c 2 #:dur 20 #:loud_t (const (db -30))
              #:pitch f0 #:pitch-range_t (const 6)
              #:pitch-speed_t (const 1.0)
              #:pdur_t (bpfun/exp (0.0 4.0)(44.0  0.2)(50.0  0.1))
              #:density_t  (bpfun/exp (50.0 40.0)(60.0  0.2))
              #:partial-range_t (const 2.0) #:ratio 8/7
              #:azm-speed_t (const 1.)
              #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
              #:azm-circular? #t
              #:diststd_t (const 10.0)
              #:dist-start 20.0
              #:distwarp -0.1
              #:distllim_t (const 1.0)
              #:distulim_t (const 5.0))

(rw5c 2 #:dur 20 #:loud_t (const (db -30))
              #:pitch f0 #:pitch-range_t (const 6)
              #:pitch-speed_t (const 1.0)
              #:pdur_t (bpfun/exp (0.0  0.2)(5.0  0.1))
              #:density_t  (bpfun/exp (0.0 40.0))
              #:partial-range_t (const 2.0) #:ratio 8/7
              #:azm-speed_t (const 1.)
              #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
              #:azm-circular? #t
              #:diststd_t (const 10.0)
              #:dist-start 20.0
              #:distwarp -0.1
              #:distllim_t (const 1.0)
              #:distulim_t (bpfun/exp (0.0 5.0)(5.0 20.0)))

(rw5c 4 #:dur 40 #:loud_t (const (db -30))
      #:pitch f0 #:pitch-range_t (bpfun/exp (0.0 6.0) (20.0 20.0)(40.0 6))
      #:pitch-speed_t (const 1.0)
      #:pdur_t (bpfun/exp (20.0 0.1)(30.0 0.03))
      #:density_t  (bpfun/exp (0.0 0.1)(10.0 40.0)(20.0 40.0)(30. 40.)(40. 0.2))
      #:partial-range_t (const 2.0) #:ratio 8/7
      #:azm-speed_t (const 1.)
      #:azm-lower-limit_t (const (- pi)) #:azm-upper-limit_t (const pi)
      #:azm-circular? #t
      #:diststd_t (bpfun/exp (0.0 1.0) (10.0 20.0))
      #:dist-start 40.0
      #:distwarp -0.1
      #:distllim_t (const 1.0)
      #:distulim_t (bpfun/exp (0.0 40.0) (10.0 20.0)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

((bpfun/exp (0.0 40.0) (10.0 20.0)) 0.01)

(define rw_1 (ran:random-walk/2^
              #:start-position 10.0
              #:std_t (const 1.0)
              #:warp 0.0
              #:lower-limit_t (const 1.0)
              #:upper-limit_t (const 2.0)))

(rw_1 0.0)


(require plot)
(plot (function (ran:random-walk/2^
                 #:start-position 1.0
                 #:std_t (const 1.0)
                 #:warp 0.0
                 #:lower-limit_t (const 1.0)
                 #:upper-limit_t (const 10.0)))
      #:x-min 0
      #:x-max 10.
      #:y-min 1.0
      #:y-max 10.0)

(define rw1x (ran:random-walk/2^
       #:start-position 1.0
       #:std_t (const 1.0)
       #:warp 0.0
       #:lower-limit_t (const 1.0)
       #:upper-limit_t (const 10.0)))

(rw1x 0.0)

(let ((spos 0)
      (ll 0)
      (ul 3.321928094887362)
      (r  3.321928094887362))
  (limit (/ (- spos ll) r) 0.0 1.0))

(require racket/trace)
(trace limit)

 (define rw_3 (ran:random-walk
                  #:start-position 13.0
                  #:std_t (const 1.0)
                  #:warp 0.0
                  #:lower-limit_t (const 0.0)
                  #:upper-limit_t (bpfun/exp (0. 13.0)(1.0 1.0))
                  #:circular #f))
(rw_3 1.0)

|#
