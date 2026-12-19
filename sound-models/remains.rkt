#lang racket/base

(provide remains1
         remains2
         remains3
         remains4
         remains5
         remains6)

(require racket/function
         plums/math
         plums/base/bpfun
         plums/sound-model
         plums/sound-model/repository/iteration
         plums/sound-model/repository/partials)

;; (define-namespace-anchor a)
;; (define ns (namespace-anchor->namespace a))
;; (current-namespace ns)

;; Iterate randomly over rectangular membrane partials.
;; #:rf is the ratio between the the fundamental pitch and the first partial. 
(def-sound-model (remains1 #:dur (dur 10.0) 
                           #:loud (loud (db -40))
                           #:fade-in (fade-in 0.001)
                           #:fade-out (fade-out_ #f)
                           #:fade-level (fade-level (db -30))
                           #:pitch (pitch 70.)
                           #:n (n 50)
                           #:prange (prange 50.0)
                           #:pdur (pdur 3.4)
                           #:density (density 500.0)
                           #:rf (rf 1.0)
                           #:xy (xy 1.0) 
                           #:slope (slope -4)
                           #:dist (dist 2.0)
                           #:azm (azm 0.0))
  (define fade-out (if fade-out_ fade-out_ fade-in))
  (define p1 (rectangular-membrane-partials #:np n #:nq n #:Lx 1 #:Ly xy))

  (iter12 #:dur dur
          #:loud_t (bpfun/exp (0.0 (* loud fade-level))
                              ((* dur fade-in) loud)
                              ((* dur (- 1.0 fade-out)) loud)
                              (dur (* loud fade-level)))
          #:rf_t (const rf)
          #:pitch_t (const pitch)
          #:partials (partial-sieve p1 pitch 40)
          #:partial-range_t (const prange)
          #:partial-dur_t (const pdur)
          #:betar_t (const 0.3)
          #:density_t (const density)
          #:slope slope
          #:gliss_t (const 0.0)
          #:azm_t (const azm)
          #:dist_t (const dist)))

;; Iterate randomly over given partials.
(def-sound-model (remains2 #:dur (dur 10.0)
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
                  #:gliss (gliss 0.0)
                  #:azm (azm 0.0)
                  #:dist (dist 2.0))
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
            #:azm_t (const azm)
            #:dist_t (const dist))))

;; Like remains2 but with partials hard-wired rectangular-membrane-partials.
(def-sound-model (remains3 i #:dur (dur 20.0)
                           #:loud (loud (db -50))
                           #:f0 (f0 27.5)
                           #:f1 (f1 #f) 
                           #:gliss (gliss 0.0)
                           #:fade-in (fade-in 0.25)
                           #:fade-out (fade-out #f)
                           #:n (n 60)
                           #:step (step 400)
                           #:range (range 400) ; in cent
                           #:dist (dist 10.0)
                           #:azm (azm 0.0))
  (let ((f1 (if f1 f1 f0)))
    (remains2 #:dur dur #:loud loud #:pitch (cent 0 f0) #:slope -0.5
              #:dist dist #:azm azm
              #:fade-in fade-in #:fade-out fade-out #:gliss gliss
              #:partials (filter-partials
                          (rectangular-membrane-partials #:np n #:nq n
                                                         #:Lx 1 #:Ly 1)
                          f0
                          (cent (* step i) f1)
                          (cent (+ (* step  i) range) f1)
                          40))))

(def-sound-model (remains4 #:dur (dur 10.0)
                  #:fade-in (fade-in 0.25)
                  #:fade-out (fade-out #f)
                  ;#:fade-level (fade-level (db -30))
                  #:loud (loud (db -40))
                  #:pitch (pitch 70.)
                  #:partials (partials #f)
                  #:n (n 50)
                  #:xy (xy 1)
                  #:density_t (density (const 300))
                  #:prange (prange 50.0)
                  #:pdur_t (pdur (const 3.4))
                  #:rf (rf 1.0)
                  #:slope (slope 0)
                  #:gliss (gliss 0.0)
                  #:azm (azm 0.0)
                  #:dist (dist 2.0))
  (define part (if partials
                   partials
                   (rectangular-membrane-partials #:np n #:nq n #:Lx 1 #:Ly xy)))
  (define fade-out_ (if fade-out fade-out fade-in))
  (iter12 #:dur dur
          #:loud_t (bpfun/exp (0.0 (* (db -30) loud))
                              ((* fade-in dur) loud)
                              ((* (- 1 fade-out_) dur) loud)
                              (dur (* (db -30) loud)))
          #:rf_t (const rf)
          #:pitch_t (const pitch)
          #:partials (partial-sieve part pitch 40)
          #:partial-range_t (const prange)
          #:partial-dur_t pdur
          #:betar_t (const 0.3)
          #:density_t density
          #:slope slope
          #:gliss_t (const gliss)
          #:azm_t (const azm)
          #:dist_t (const dist)))

;;; Spatialization 2D in rectangular coordinates
(def-sound-model (remains5 i #:dur (dur 10.0)
                  #:loud (loud (db -40))
                  #:f0 (f0 27.5) 
                  #:f1 (f1 #f)
                  #:gliss (gliss 0.0)
                  #:fade-in (fade-in 0.25)
                  #:fade-out (fade-out #f)
                  #:n (n 60)
                  #:step (step 400)                  
                  #:range (range 400)
                  #:density (density 300)
                  #:prange (prange 50.0)
                  #:pdur (pdur 3.4)
                  #:rf (rf 1.0)
                  #:slope (slope 0)
                  #:doppler? (doppler? #t)
                  #:x_t (x (const 0.0))
                  #:y_t (y (const 1.0)))
  (let ((fade-out (if fade-out fade-out fade-in))
        (f1 (if f1 f1 f0)))
    (iter13 #:dur dur
            #:loud_t (bpfun/exp (0.0 (* (db -30) loud))
                                ((* fade-in dur) loud)
                                ((* (- 1 fade-out) dur) loud)
                                (dur (* (db -30) loud)))
            #:rf_t (const rf)
            #:pitch_t (const f0)
            #:partials (filter-partials
                          (rectangular-membrane-partials #:np n #:nq n
                                                         #:Lx 1 #:Ly 1)
                          f0
                          (cent (* step i) f1)
                          (cent (+ (* step  i) range) f1)
                          40)
            #:partial-range_t (const prange)
            #:partial-dur_t (const 3.4)
            #:betar_t (const 0.3)
            #:density_t (const density)
            #:slope slope
            #:gliss_t (const gliss)
            #:doppler? doppler?
            #:x_t x
            #:y_t y)))

;;; as remains1 but with dynamic rf
(def-sound-model (remains6 #:dur (dur 10.0) 
                           #:loud (loud (db -40))
                           #:fade-in (fade-in 0.001)
                           #:fade-out (fade-out_ #f)
                           #:fade-level (fade-level (db -30))
                           #:pitch (pitch 70.)
                           #:n (n 50)
                           #:rf_t (rf_t (const 1.0))
                           #:prange_t (prange_t (const 50.0))
                           #:pdur_t (pdur_t (const 3.4))
                           #:density_t (density_t (const 500.0))
                           #:xy (xy 1.0) 
                           #:slope (slope -4)
                           #:dist_t (dist_t (const 2.0))
                           #:azm_t (azm_t (const 0.0)))
  (define fade-out (if fade-out_ fade-out_ fade-in))
  (define p1 (rectangular-membrane-partials #:np n #:nq n #:Lx 1 #:Ly xy))

  (iter12 #:dur dur
          #:loud_t (bpfun/exp (0.0 (* loud fade-level))
                              ((* dur fade-in) loud)
                              ((* dur (- 1.0 fade-out)) loud)
                              (dur (* loud fade-level)))
          #:pitch_t (const pitch)
          #:partials (partial-sieve p1 pitch 40)
          #:rf_t rf_t
          #:partial-range_t prange_t
          #:partial-dur_t pdur_t
          #:betar_t (const 0.3)
          #:density_t density_t
          #:slope slope
          #:gliss_t (const 0.0)
          #:azm_t azm_t
          #:dist_t dist_t))
