#lang racket/base

(provide (all-defined-out))

;;; 5:th step beats better with 791 instead of 784
(define scale-1 '(0.0 220.0 407.0 584.0 791.0 919.0 1109.0))
(define scale-1a '(0.0 190.0 382.0 599.0 791.0 907.0 1099.0))
(define scale-1b '(0.0 193.0 354.0 599.0 795.0 900.0 1102.0))

(define scale-2 '(0.0 110.0 220.0 361.0 407.0 442.0 584.0 791.0 820.0 919.0
                      1046.0 1109.0))
