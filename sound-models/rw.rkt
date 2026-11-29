#lang racket

;(provide (except-out (all-defined-out)
;                     a))

(provide (all-defined-out))

(require plums/math
         plums/random/fbm
         plums/sound-model
         plums/sound-model/repository/partials
         plums/sound-model/repository/iteration)

;(define-namespace-anchor a)
;(define ns (namespace-anchor->namespace a))
;(current-namespace ns)

#;(def-sound-model (rw5c (n 1) 
              #:dur (dur 10.)
              #:loud_t (loud (const (db -30)))
              #:pdur_t (pdur (const .125)) 
              #:density_t (density (const 125))
              #:ratio (ratio 4/3) 
              #:slope (slope -3)
              #:pitch (pitch 55)
              #:partial-range_t (partial-range (const 5.0))
              #:pitch-range_t (pitch-range (const 20.0))
              #:pitch-start (pitch-start 1.0)
              #:pitch-speed_t (pitch-speed (const 0.125))
              #:pitch-warp (pitch-warp 0.0)
              #:azm-speed_t (azm-speed (const 0.05))
              #:azm-start (azm-start 0.0)
              #:azm-lower-limit_t (azm-lower-limit (const -1.5))
              #:azm-upper-limit_t (azm-upper-limit (const 1.5))
              #:azm-circular? (azm-circular? #f)
              #:diststd_t (diststd (const 0.05))
              #:dist-start (dist-start 1.0)
              #:distwarp (distwarp 0.0)
              #:distllim_t (distllim (const 1.0))
              #:distulim_t (distulim (const 20.0)))
  (for ((i (in-range n)))
    (iter10 #:dur dur
            #:loud_t loud #:partial-range_t partial-range #:pitch pitch
            #:slope slope #:pdur_t pdur #:density_t density #:ratio ratio
            #:rf_t (ran:fbm^2 #:start-position pitch-start
                              #:speed_t pitch-speed
                              #:lower-limit_t (const 1.0)
                              #:upper-limit_t pitch-range
                              #:warp pitch-warp)
            #:azm_t (ran:fbm #:start-position azm-start
                             #:speed_t azm-speed
                             #:lower-limit_t azm-lower-limit
                             #:upper-limit_t azm-upper-limit
                             #:circular? azm-circular?)
            #:dist_t (ran:fbm #:start-position dist-start
                              #:speed_t diststd #:warp distwarp
                              #:lower-limit_t distllim
                              #:upper-limit_t distulim))))

;;; using azm-center and azm-range
(def-sound-model (rw5f #:n (n 1) 
                      #:dur (dur 10.)
                      #:ratio (ratio 4/3) 
                      #:slope (slope -3)
                      #:break_t (break_t (const #f))
                      #:loud_t (loud_t #:exp 0.0001 0.1 0.001)
                      #:density_t (density_t #:exp 0.1 2000.0 25.0)
                      #:partial-dur_t (partial-dur_t #:exp 0.1 60.0 10.0)
                      #:partial-range_t (partial-range_t #:exp 1.0 5.0 2.0)
                      #:betar_t (betar_t 0.001 0.999 0.3)
                      ;;; Pitch
                      #:pitch (pitch 55)
                      #:pitch_t (pitch_t #:range #:exp 1.0 100.0 1.0 2.0)
                      #:pitch-speed_t (pitch-speed_t #:exp 0.2 1000.0 5.0)
                      #:pitch-start (pitch-start #:exp #:static 1.0 100.0 1.0)
                      #:pitch-H (pitch-H #:static 0.0 1.0 0.75)
                      #:pitch-warp (pitch-warp #:static -1.0 1.0 0.0)
                      #:gliss_t (gliss_t -5.0 5.0 0.0)
                      ;;; Azimuth
                      #:azm-range_t (azm-range_t  0 pi pi)
                      #:azm-center_t (azm-center_t -pi pi 0.0)
                      #:azm-speed_t (azm-speed_t #:exp 0.01 40.0 1.0)
                      #:azm-start (azm-start #:static -pi pi 0.0)
                      #:azm-circular? (azm-circular #f)
                      #:azm-H (azm-H #:static 0.0 1.0 0.75)
                      ;;; Distance
                      #:dist_t (dist_t #:range #:exp 0.99 20.0 0.99 20)
                      #:dist-speed_t (dist-speed_t #:exp 0.1 100.0 1.0)
                      #:dist-start (dist-start #:static 1.0 20.0 1.0)
                      #:dist-H (dist-H #:static 0.0 1.0 0.75)
                      #:dist-warp (dist-warp #:static -1.0 1.0 0.2))
  (with-split-behavior ((pitch_t pitch-low_t pitch-high_t)
                        (dist_t dist-low_t dist-high_t))
    (for ((i (in-range n)))
      (iter10 #:dur dur
              #:break_t break_t
              #:loud_t loud_t
              #:partial-range_t partial-range_t
              #:pitch pitch
              #:slope slope
              #:pdur_t partial-dur_t
              #:betar_t betar_t
              #:density_t density_t
              #:ratio ratio
              #:gliss_t gliss_t
              #:rf_t (ran:fbm^2 #:start-position pitch-start
                                #:H pitch-H
                                #:speed_t pitch-speed_t
                                #:lower-limit_t pitch-low_t
                                #:upper-limit_t pitch-high_t
                                #:warp pitch-warp)
              #:azm_t (ran:fbm #:start-position azm-start
                               #:H azm-H
                               #:speed_t azm-speed_t
                               #:center_t azm-center_t
                               #:range_t azm-range_t
                               #:circular? azm-circular)
              ;; N.B. construct the fbm generator ONCE, outside the λ —
              ;; constructing it per call allocates an fgn plan + an
              ;; fgn-fftw-size buffer and runs a full FFT batch per fof
              ;; (memory leak + ~1 ms/fof; see plums c2e3e061).
              #:dist_t (let ([fbm (ran:fbm #:start-position dist-start
                                           #:H dist-H
                                           #:speed_t dist-speed_t
                                           #:warp dist-warp
                                           #:lower-limit_t dist-low_t
                                           #:upper-limit_t dist-high_t)])
                         (λ (t)
                           (define d (fbm t))
                           (if (< d 1.0) 0.0 d)))))))

;;;..................................................................... rw12 ...
;;;
;;; Random walk process for pitch, azimuth and distance using iter12 as model.
;;; 
;;;..............................................................................

(def-sound-model (rw12 #:dur (dur 5.0)
                       #:n (n 1)
                       #:break_t (break (const #f))
                       #:partials (partials free-bar-partials)
                       #:slope (slope -9)
                       #:loud_t (loud #:exp 0.0001 0.1 0.001)
                       #:pitch_t (pitch_t (const (cent 0 55)))
                       #:partial-dur_t (partial-dur #:exp 0.01 10.0 0.4)
                       #:density_t (density #:exp 0.5 2000.0 300.0)
                       #:betar_t (betar #:exp 0.01 0.99 0.3)
                       ;;; Pitch
                       #:pitch-start (pitch-start #:static 1.0 20.0 1.0)
                       #:pitch-range_t (pitch-range_t #:range #:exp 0.99 20.0 0.99 20.0)
                       #:partial-range_t (partial-range #:exp 1.0 20.0 1.0)
                       #:pitch-speed_t (pitch-speed #:exp 0.1 100.0 1.0)
                       #:pitch-H (pitch-H #:static 0.0 1.0 0.75)
                       #:pitch-warp (pitch-warp #:static -1.0 1.0 0.2)
                       ;;; Azimuth
                       #:azm-start (azm-start #:static -pi pi 0.0)
                       #:azm-low_t (azm-low #f) ;;; TODO: combinde as azm
                       #:azm-high_t (azm-high #f)
                       #:azm-center_t (azm-center -pi pi 0.0)
                       #:azm-range_t (azm-range  0 (* 2.0 pi) (/ pi 2.0))
                       #:azm-H (azm-H #:static 0.0 1.0 0.75)
                       #:azm-speed_t (azm-speed #:exp 0.01 40.0 1.0)
                       #:azm-circular? (azm-circular #f)
                       ;;; Distance
                       #:dist-start (dist-start #:static 1.0 20.0 1.0)
                       #:dist_t (dist #:range #:exp 0.99 20.0 0.99 20)
                       #:dist-speed_t (dist-speed #:exp 0.1 100.0 1.0)
                       #:dist-H (dist-H #:static 0.0 1.0 0.75)
                       #:dist-warp (dist-warp #:static -1.0 1.0 0.2))
  (with-split-behavior ((pitch-range_t pitch-low_t pitch-high_t)
                        (dist dist-low dist-high))
    (let-values (((azm-a azm-b)
                  (if (or azm-low azm-high)
                      (values
                       (or azm-low (const (- pi)))
                       (or azm-high (const pi)))
                      (values
                       (lambda (t) (- (azm-center t) (azm-range t)))
                       (lambda (t) (+ (azm-center t) (azm-range t)))))))
      (for ((i (in-range n)))
        (iter12 #:dur dur
                #:break_t break
                #:loud_t loud
                #:partial-range_t partial-range
                #:pitch_t pitch_t
                #:slope slope
                #:partial-dur_t partial-dur
                #:betar_t betar
                #:density_t density
                #:partials partials
                #:rf_t (ran:fbm^2 #:start-position pitch-start
                                  #:H pitch-H
                                  #:speed_t pitch-speed
                                  #:lower-limit_t pitch-low_t
                                  #:upper-limit_t pitch-high_t
                                  #:warp pitch-warp)
                #:azm_t (ran:fbm #:start-position azm-start
                                 #:H azm-H
                                 #:speed_t azm-speed
                                 #:lower-limit_t azm-a
                                 #:upper-limit_t azm-b
                                 #:circular? azm-circular)
                ;; Same hoist as rw5f's dist_t: one generator, not one per fof.
                #:dist_t (let ([fbm (ran:fbm^2 #:start-position dist-start
                                               #:H dist-H
                                               #:speed_t dist-speed
                                               #:warp dist-warp
                                               #:lower-limit_t dist-low
                                               #:upper-limit_t dist-high)])
                           (λ (t)
                             (define d (fbm t))
                             (if (< d 1.0) 0.0 d))))))))


;; Shared by every rw12b note: rebuilding this 40 000-partial table on each
;; note-on allocated megabytes per note, which drove GCs during live playing.
;; partial-sieve only reads it (it scales a copy).
(define membrane-200x200
  (rectangular-membrane-partials #:np 200 #:nq 200 #:Lx 1 #:Ly 1))

(def-sound-model-proxy (rw12b #:n (n 1)
                              #:slope (slope -3.0)
                              #:dur (dur +inf.0)
                              #:break_t break_t
                              #:pitch pitch
                              #:velocity (velocity 65))
  (rw12 #:dur dur
        #:n n 
        #:slope slope
        #:pitch_t (λ any pitch) ;(const pitch)
        #:break_t break_t
        #:partials (partial-sieve membrane-200x200 pitch 10)))
