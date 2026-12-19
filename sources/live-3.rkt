#lang plums/base

;;; This implements the controlling of second order sound models.
;;; Now it's rotating.

;;; TODO: The lowest frequency only appears once, at the start.

(require plums/gui/ostac/ostac
         plums/gui/ostac/surface
         plums/midi/midi-keys
         "rotate.rkt") ;; defines rw-m3b

(surface-data-directory (build-path (plums-path 'proj) "data"))

;;;................................................................... Scales ...

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2 '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define fref-1 110.0)
(define fref-2 55.0)
(define keymap-1 (make-keymap midi-keys-set-1 scale-1 fref-1))

;;;.................................................................. Surface ...

(define t1_brk #f)
(define t1 #f)
(define t2_brk #f)
(define t2 #f)

(define root-1 (new root% (name 'root)))

(define surface-1
  (new surface%
    (name 'tab-1)
    (parent root-1)
    (sound-model rw-m3b)
    (midi-channel 1)
    (keymap (make-keymap midi-keys-set-1 scale-1 fref-1))
    #; (data-path (build-path project-path "data"))))

(define surface-2
  (new surface%
    (name 'tab-2)
    (parent root-1)
    (sound-model rw-m3b)
    (midi-channel 2)
    (keymap (make-keymap midi-keys-set-1 scale-1 fref-1))
    #; (data-path (build-path project-path "data"))))

(ostac-start-and-load root-1)

#|
(define (hand-r-handler x y z)
  (send ip-1 ctrl-point-set! (circle x (- 1.0 z)))
  (send ctrl-panel-1 ctrl-memory-set! (list y) '(13)))

(define (t1-activate-handler e v)
   (if (= v 1)
       (begin
         (set! t1_brk #f)
         (t1 80))
       (set! t1_brk #t)))

(define (t2-activate-handler e v)
   (if (= v 1)
       (begin
          (set! t2_brk #f)
          (t2 (cent 220 80)))
       (set! t2_brk #t)))
|#


;(set-field! on-hand-r-pos leap-1 hand-r-handler)
;(set-field! on-event (send ctrl-panel-1 get-child 'activate) t1-activate-handler)
;(set-field! on-event (send ctrl-panel-2 get-child 'activate) t2-activate-handler)

#|
;;;........................................... Mapping surface to sound model ...
;;; This is old stuff, not working any more.


;;;.............................................................. key binding ...

(require plums/midi/sampler)

(define scale-1 '(0.0 220.0 407.0 584.0 784.0 919.0 1109.0))
(define scale-2
  '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 784.0 820.0 919.0 1046.0 1109.0))

(define keyhandler-1 (send root-1 find-child "tab-1/keyhandler"))
(define keyhandler-2 (send root-1 find-child "tab-2/keyhandler"))

(send keyhandler-1 bind-keys-2-midi alpha-keys #:channel 1)
(send keyhandler-2 bind-keys-2-midi alpha-keys #:channel 2)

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

(define sampler-1
  (new sampler%
       (pattern #rx"/midi/[0-9]+/1/note_(on|off)$")))
(send sampler-1 activate)

(define sampler-2
  (new sampler%
       (pattern #rx"/midi/[0-9]+/2/note_(on|off)$")))
(send sampler-2 activate)

;;; problem is that the active sampler is not controlled by the selection of tabs
;;; There are two solutions, activate/deactivate the samplers or have different
;;; set of keys for different tabs. The first alternativ is attractive by that it's
;;; much more flexible.

(sampler-bind-key-sets sampler-1 sm1 key-sets-1 scale-1 55.0)

(sampler-bind-key-sets sampler-2 sm2 key-sets-1 scale-1 27.5)

(define ostac-port (config 'open-stage-control 'port))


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
;;;==============================================================================
#|
(set! t1_brk #f)
(set! t1_brk #t)

(sm1 110.0 (λ () t1_brk))
(sound-model-source rw-m3)
(sound-model-srcloc rw-m3)

(for ((s (get-field state-table keyhandler-1))
      (i (in-naturals)))
  (when (not (zero? s)) (println i)))


(require plums/base/config)
(config 'open-stage-control 'port)

(send keyhandler-1 dump-action-table)

(send keyhandler-1 set-key-mode! #\1 1)
(send keyhandler-2 set-key-mode! #\1 1)
(vector-set! (get-field mode-table keyhandler-1) (char->integer #\1) 1)
(vector-set! (get-field mode-table keyhandler-2) (char->integer #\1) 1)

(vector-ref (get-field mode-table keyhandler-1) (char->integer #\1))
(vector-ref (get-field mode-table keyhandler-2) (char->integer #\1))

(zero? (bitwise-and 305 256))
(zero? (bitwise-and 49 256))
(bitwise-and 305 255)

(osc-send #:port 9100 '/root/tab-1 1)
(dp-event-get-methods '/root/tab-1)

(get-field active? keyhandler-1)

(get-field parent (get-field parent keyhandler-1))

(osc-send #:port 9100 '/root 1)

(osc-send #:port 9100 '/root 0)
(osc-send #:port 9100 '/root 1)

(define incr (curry + 1))
(incr 2)


(bind-key-sets keyhandler-1 t4 55.0)
(bind-key-sets keyhandler-2 t5 27.5)


(bind-key-to-sm keyhandler-1 t6 #\p  55.0 )
(bind-key-to-sm keyhandler-1 t6 #\o  55.0 784.0)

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
;;;..................................................................... Tools...

(dp-event-hook-set! println)
(dp-event-hook-set! #f)

;;;.................................................. Control state recording ...

(require racket/list
         racket/flonum
         math/flonum
         plums/control-state/control-state
         plums/control-state/control-state-sequence
         plums/control-state/control-state-sampling)

(define recorder (new control-state-recorder% (control-state ctrl-state-1)))

(send recorder run)
(send recorder stop)
(get-field my-thread recorder)
(thread-running? (get-field my-thread recorder))

(define seq (get-field sequence recorder))
(send seq store "/tmp/css-test.csr")
(define seq (control-state-sequence-load "/tmp/css-test.csr"))

(file-exists? "/tmp/css-test.csr")

(define chunks  (get-field chunks seq))

(define (frames-in-chunks seq)
 (for/sum ((ch (get-field chunks seq)))
   (flvector-length (vector-ref ch 0))))

(define (chunk-structure seq)
  (cond ((or (not seq)(null? seq))
         (printf "SC-Sequence does not contain any chunks~n"))
        (else

         (define chunks  (get-field chunks seq))
         (define nchunks  (vector-length chunks))
         (printf "Number of chunks: ~a~n" nchunks)
         (printf "Number of channels: ~a~n" (vector-length (vector-ref chunks 0)))
         (printf "Seq objects nframe: ~a~n" (get-field nframes seq))
         (printf "Number of frames in chunks: ~a~n"  (frames-in-chunks seq)))))

(define (truncate-last-chunk seq (nframes #f))
  (define n (if nframes nframes (get-field nframes seq)))
  (define m (vector-length (get-field chunks seq)))
  (define chunk (vector-ref (get-field chunks seq) (sub1 m)))
  (define k
    (if (> m 1)
        (- ((get-field chunk-size seq)(- m 2)) n)
        n))
  (for ((c chunk)
        (i (in-naturals)))
    (vector-set! chunk i (flvector-copy! (flvector-make k) 0 c 0 k))))



(chunk-structure seq)

(get-field control-state seq)
(get-field control-state-info seq)

(define (chunk-length seq)
  (for/sum ((c (get-field chunks seq)))
    (flvector-length (vector-ref c 0))))

(define (seq-consistant? seq)
  (define cinfo (get-field control-state-info seq))
  (define nchans (+ (control-info-index (last cinfo))
                    (control-info-size (last cinfo))))
  (define chunks (get-field chunks seq))
  (define chunk-size (get-field chunk-size seq))
  (and (eqv? (vector-length (vector-ref chunks 0)) nchans)
       (eqv? (chunk-length seq) (get-field nframes seq))
       (for/and ((i (in-range (sub1 (vector-length chunks))))
                 (c chunks))
         (eqv? (flvector-length c) chunk-size))))

(seq-consistant? seq)

(define player
  (new control-state-player% (sequence  (get-field sequence recorder))))

(send player run)
(send player stop)

;;;..............................................................................

(send root-1 export-to-ostac "data")

(set-all-keys-color! 'magenta)


;;;.... event timing

(require math/statistics)

(define etime '())

(osc-listener-hook-set!
 (lambda (e)
   (set! etime (cons (event-time e) etime))))

(mean
(let loop ((l (reverse etime))

           (r '()))
  (if (null? (cdr l))
      r
      (loop
       (cdr l)
       (cons (- (cadr l)(car l)) r))))

)

(send root-1 export-to-ostac control-surface)
(send root-1 export-to-ostac (build-path project-path "osc" "gui-3.json"))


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



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(grep "ambdec")

:;;.............................................................. key binding ...

(let ((fref 80.0))
  (bind-key #\q
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t1_brk #f)
                    (t1 (cent 0 fref)))
                  (set! t1_brk #t)))))


(let ((fref 27.5))
  (bind-key #\q
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t1_brk #f)
                    (t1 (cent 0 fref)))
                  (set! t1_brk #t))))

  (bind-key #\w
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t1_brk #f)
                    (t1 (cent 1200 fref)))
                  (set! t1_brk #t))))

  (bind-key #\e
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t1_brk #f)
                    (t1 (cent 2400 fref)))
                  (set! t1_brk #t))))
  (bind-key #\r
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t1_brk #f)
                    (t1 (cent 3600 fref)))
                  (set! t1_brk #t))))

  (bind-key #\t
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t1_brk #f)
                    (t1 (cent 4800 fref)))
                  (set! t1_brk #t))))
  (bind-key #\y
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t1_brk #f)
                    (t1 (cent 6000 fref)))
                  (set! t1_brk #t))))

  ;;; 2
  (bind-key #\a
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t2_brk #f)
                    (t2 (cent 220 fref)))
                  (set! t2_brk #t))))
  (bind-key #\s
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t2_brk #f)
                    (t2 (cent 1420 fref)))
                  (set! t2_brk #t))))

  (bind-key #\d
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t2_brk #f)
                    (t2 (cent 2620 fref)))
                  (set! t2_brk #t))))

  (bind-key #\f
            (lambda (state)
              (if (= state 1)
                  (begin
                    (set! t2_brk #f)
                    (t2 (cent 3820 fref)))
                  (set! t2_brk #t))))
  )

(bind-key #\p
          (lambda (state)
            (if (= state 1)
                (begin
                  (set! t1_brk #f)
                  (t1 160.0))
                (set! t1_brk #t))))

(bind-key #\l
          (lambda (state)
            (if (= state 1)
                (begin
                  (set! t2_brk #f)
                  (t2 (cent 220 80.0)))
                (set! t2_brk #t))))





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

;;;............................................................. key-handler% ...

(for ((w (get-field widgets tab-1)))
  (filter

(define keyhandler-1 (findf (lambda (x) (is-a? x key-handler%)) (get-field widgets tab-1)))
(define keyhandler-2 (findf (lambda (x) (is-a? x key-handler%)) (get-field widgets tab-2)))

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
(dynamic-rerequire 'plums/gui/ostac)
 (require plums/gui/ostac)

(current-module-path-for-load 'plums/gui/ostac)

(send kh-1 generate-ostac-data)

(generic ostac-object% generate-ostac-data)

(send tab-1 index)
(send tab-2 index)

(get-field name (get-field parent keyhandler-1))
(send (get-field parent keyhandler-1) index)
(get-field name (get-field parent keyhandler-2))
(send (get-field parent keyhandler-2) index)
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







(define target
  (format "~a:~a"
          (osc-listener-host (osc-current-listener))
          (osc-listener-port (osc-current-listener))))


(send ctrl-state-1 dump-values)

(define stripe (send ctrl-panel-1 get-child 'pdur))

(send stripe bind-acquired 0)

(event-has-method? '/bind-alert)
(event-get-methods '/bind-alert)


(require plums/base/fofs)

(fofs-hook-set!
 (λ (t freq ampl alpha beta gliss pan1 pan2 pan3 phi amin cutoff)
   (printf "~a ~a ~a ~a ~a ~a ~a ~a ~a ~a ~a ~a~n"
           t freq ampl alpha beta gliss pan1 pan2 pan3 phi amin cutoff)))

(fofs-hook-set!)
(fofs-defaults #:amin 0.1 #:cutoff 0.001)

(surface-data-directory)

;;;=============================================================================

(define (make-caller-from-current-state state)
  (define values (get-field value-state ctrl-state-1))

(for/list ((cinfo (in-list (get-field ctrl-info  ctrl-state-1))))
  (control-info-name cinfo))

;mapping
(define args
'(name #:dur +inf.0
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
         #:dist-warp-2 ((behavior ctrl-state dist-warp-2) 0.0)))

(define args
 '(rw-m2 #:dur +inf.0
         #:break_t breaker
         #:loud_t (behavior ctrl-state loud 0 db)
         #:f0_t (const pitch)
         #:pdur_t (behavior ctrl-state pdur)
         #:model (λ (pdur loud f0 pitch p-range dist azm betar t)
                   #;(printf "pdur: ~a loud ~a f0 ~a  pitch ~a dist ~a azm ~a betar ~a~n"
                             (~f pdur) (~f loud) (~f f0) (~f pitch) (~f dist) (~f azm) (~f betar))
                   (rm2a #:dur pdur
                         #:loud loud
                         #:dist dist
                         #:azm azm
                         #:beta betar
                         #:pitch f0
                         #:ratio pitch
                         #:range p-range
                         #:n 5))

         #:density_t (behavior ctrl-state density)
         #:betar_t (behavior ctrl-state attack)

         #:pitch-start (constant ctrl-state p-start)
         #:pitch-H (constant ctrl-state p-H)
         #:pitch-warp  0.0
         #:pitch-low_t (behavior ctrl-state pitch 0)
         #:pitch-high_t (behavior ctrl-state pitch 1)
         #:pitch-speed_t (behavior ctrl-state p-speed)
         #:p-range_t  (behavior ctrl-state p-range)

         #:azm-start (constant ctrl-state a-start)
         #:azm-H  (constant ctrl-state a-H)
         #:azm-speed_t (behavior ctrl-state a-speed)
         #:azm-center_t (behavior ctrl-state a-cent)
         #:azm-range_t (behavior ctrl-state a-range)
         #:azm-circular? #f

         #:dist-start (constant ctrl-state d-start)
         #:dist-H (constant ctrl-state d-H)
         #:dist-warp (constant ctrl-state d-warp)
         #:dist-speed_t (behavior ctrl-state d-speed)
         #:dist-low_t (behavior ctrl-state dist 0)
         #:dist-high_t (behavior ctrl-state dist 1)))

(require racket/trace)

(get-cinfo (get-field ctrl-info  ctrl-state-1) 'd-H)

(get-base-index (get-field ctrl-info  ctrl-state-1) 'd-H)


((freeze ctrl-state-1 p-start))
((behavior ctrl-state-1 loud 0 db) 0.0)
(constant ctrl-state-1 loud)
(build-arglist args  ctrl-state-1)

(untrace behavior->value)
(untrace get-base-index)

(procedure-keywords rw-m2)
(procedure-keywords proc1)

(proc1 #:dur 5
         #:f0_t (const 110.0)
         #:break_t (const #f)
         #:model (λ (pdur loud f0 pitch p-range dist azm betar t)
                   (rm2a #:dur pdur
                         #:loud loud
                         #:dist dist
                         #:azm azm
                         #:beta betar
                         #:pitch f0
                         #:ratio pitch
                         #:range p-range
                         #:n 5)))
|#
(module+ debug
  (provide build-arglist)
  (require (only-in plums/sound-model/core control-info-name control-info-index))

  ;(define (match-lists ls1 ls2)
  ;  (for/list ((e ls1))

  (define (extract-kw sexp)
    (let loop ([pos (cdr sexp)]
               [r '()])
      (if (null? pos)
          (reverse r)
          (loop (cddr pos) (cons (car pos) r)))))

  (define (pair-kw-val arglist)
    (let loop ([pos arglist]
               [r '()])
      (if (null? pos)
          (reverse r)
          (loop (cddr pos) (cons (list (car pos) (cadr pos)) r)))))

  (define (accessor->value sexp ctrl-info ctrl-state)
    (define bidx (get-base-index ctrl-info (caddr sexp)))
    (define flvec (get-field value-state ctrl-state))
    (define transform identity)
    (when (and (>= (length sexp) 4) (symbol? (last sexp)))
      (set! transform (eval (last sexp))))
    (transform (cond
                 [(>= (length sexp) 4) (flvector-ref flvec (+ bidx (cadddr sexp)))]
                 [else (flvector-ref flvec bidx)])))

  ;;; Extracts values from a ctrl-state and builds a new argument list
  ;;; where the accessors are replace with this values.
  (define (build-arglist args ctrl-state)
    (define ls (pair-kw-val (cdr args)))
    (define ctrl-info (get-field ctrl-info ctrl-state))
    (for/fold ([r '()]
               #:result (reverse r))
              ([l ls])
      (cond
        [(and (list? (cadr l))
              (or (eq? (caadr l) 'behavior) (eq? (caadr l) 'constant) (eq? (caadr l) 'freeze)))
         (define kw (car l))
         (define val (accessor->value (cadr l) ctrl-info ctrl-state))
         (cons val (cons kw r))]
        [else (cons (cadr l) (cons (car l) r))])))

  (define (get-cinfo ctrl-info name)
    (findf (λ (cinfo) (eq? (control-info-name cinfo) name)) ctrl-info))

  (define (get-base-index ctrl-info name)
    (control-info-index (get-cinfo ctrl-info name))))
