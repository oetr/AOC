#lang racket

(define-syntax (~> stx)
  (syntax-case stx ()
    [(_ stage ... last)
     (with-syntax ([hole (datum->syntax stx '_)])
       #'(let* ([hole stage] ...) last))]))

(provide ~>)
