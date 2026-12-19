#lang racket

;;; Make an instrument that is handled through a score

(provide (except-out
          (all-defined-out)
          scale-1
          rythm-1
          dir))

(require racket/random
         math/flonum
         plums/base
         plums/math
         plums/sound-model/repository/partials
         plums/sound-model/repository/impulse
         plums/wb/score/wb-notation
         plums/wb/score/wb-sexpr
         plums/timeline
         ;plums/gui/beatstep
         ;plums/wb/wb-beatstep
         plums/random
         ;plums/sound-models/iteration
         ;plums/wb/wb_random_walk_1
         ;math/flonum
         "wb-rw-1.rkt"
         "../sound-models/rect-mem.rkt"
         "../sound-models/rm.rkt"
         "../sound-models/rw.rkt"
         "../sound-models/plate.rkt")

;(plums-init #:except '(open-stage-control))

(begin
  (define scale-1 '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0))
  (define rythm-1 '(1/16 1/8 1/6 1/5 1/4 1/2 1))
  (define rythm-2 '(1/8 1/6 1/5 1/4 1/2 1))
  ;  (reverse (for/list ((i (in-range 1 16))) (/ 1.0 i)))
  (define dir 0.5))

(define (rm2a-instr note time dur pitch
                    #:ratio (ratio 1.0)
                    #:dist (dist 1.0)
                    #:azm (azm 0.0))
  (rm2a #:dur dur #:pitch pitch #:ratio ratio
        #:dist dist #:azm azm))

(define instr-1
  (make-keyword-procedure
   (λ (kws kw-args note time duration pitch)
     (keyword-apply rm2a-instr kws kw-args note time duration pitch null))))


#|

(define tl-1
  (score-parse
   '(score
     (parts (p1 instr-1))
     (part p1
           (note 1/4 220. #:azm 0.0)
           (note 1/4 220. #:azm (deg->rad 60.0) #:dist 15.0)
           (note 1/4 220. #:azm (deg->rad -60.0) #:dist 5.0 #:ratio 2)))))

(tl-run tl-1)

(define tl-2
  (score-parse
   '(score
     (parts (p1 instr-1))
     (part p1
           (note 3/16 220. #:azm 0.0)
           (note 2/16 220. #:azm (deg->rad 60.0) #:dist 15.0)
           (note 2/16 220. #:azm (deg->rad -60.0) #:dist 5.0 #:ratio 2.0)
           (note 3/16 220. #:azm 0.0)
           (note 2/16 220. #:azm (deg->rad 60.0) #:dist 15.0)
           (note 2/16 220. #:azm (deg->rad -60.0) #:dist 5.0 #:ratio 2.0)
           (note 3/16 220. #:azm 0.0)
           (note 2/16 220. #:azm (deg->rad 60.0) #:dist 15.0)
           (note 2/16 220. #:azm (deg->rad -60.0) #:dist 5.0 #:ratio 2.0)))))

(tl-run tl-2)

;;;.................................................................


(define tl-evs-1 (tl-events tl-1))
(define tl-ev-1 (car tl-evs-1))

(define note-1 (tl-event-action tl-ev-1))
(note-1 0 1)

;;;.................................................................

|#
