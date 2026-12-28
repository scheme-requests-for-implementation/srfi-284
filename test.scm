#!/usr/bin/env bash
# -*- mode: scheme -*-
# SPDX-FileCopyrightText: 2026 Arne Babenhauserheide
#
# SPDX-License-Identifier: MIT
exec guile -L . "$0"
; !#

(import (define-typed) (only (srfi :26) cut) (srfi :64))

(define-inlinable (float? x)
  (and (real? x) (inexact? x)))
(define-inlinable (all-float? args)
  (let loop ((args args))
    (cond ((null? args) #t)
          ((float? (car args))
           (loop (cdr args)))
          (else #f))))

(define (magnitude x y) (sqrt (+ (* x x) (* y y))))
(define (magnitude-handtyped x y)
  (unless (and (float? x) (float? y))
    (error "expected floats" x y))
  (sqrt (+ (* x x) (* y y))))

(define-typed
  (magnitude-typed/no-return-check x y)
  (#f float? float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed
  (magnitude-typed/no-return-check-by-missing-type x y)
  (float? float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed
  (magnitude-typed/return x y)
  (float? float? float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed
  (magnitude-typed/rest-each-no-return a b . c) (float? float? :: float?)
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-one-for-all-no-return a b . c) (float? float? (:: all-float?))
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-two-alternating-no-return a b . c) (float? float? (:: float? string?))
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-each-untyped-arg-no-return a . c) (:: float?)
  (sqrt (apply + c)))

(define-typed
  (magnitude-typed/rest-each-only-no-return . c) (:: float?)
  (sqrt (apply + c)))

(define-typed
  (magnitude-typed/rest-one-for-all-only-no-return . c) ((:: all-float?))
  (sqrt (apply + c)))

(define-typed ;; alternating rest, but the same predicate, to match the call
  (magnitude-typed/rest-two-alternating-only-no-return . c) ((:: float? float?))
  (sqrt (apply + c)))

(define-typed
  (magnitude-typed/rest-each a b . c) (float? float? :: float? -> float?)
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-one-for-all a b . c) (float? float? (:: all-float?) -> float?)
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-two-alternating a b . c) (float? float? (:: float? string?) -> float?)
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-each-ret-proc-> a b . c) (float? float? :: float? (-> all-float?))
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-one-for-all-ret-proc-> a b . c) (float? float? (:: all-float?) (-> all-float?))
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-two-alternating-ret-proc-> a b . c) (float? float? (:: float? string?) (-> all-float?))
  (sqrt (+ (* a a) (* b b))))

(define-typed
  (magnitude-typed/rest-each-ret-multiple-> a b . c) (float? float? :: float? (-> float? float?))
  (values 1.0 (sqrt (+ (* a a) (* b b)))))

(define-typed
  (magnitude-typed/rest-one-for-all-ret-multiple-> a b . c) (float? float? (:: all-float?) (-> float? float?))
  (values 1.0 (sqrt (+ (* a a) (* b b)))))

(define-typed
  (magnitude-typed/rest-two-alternating-ret-multiple-> a b . c) (float? float? (:: float? string?) (-> float? float?))
  (values 1.0 (sqrt (+ (* a a) (* b b)))))

;; number range contract with rest arguments

(define-typed
  (magnitude-typed/number-range-contract a . b) ((cut = 3.0 <>) (:: (cut < 3.5 <> 5.5) string?) (-> (cut < 0.9 <> 1.1) float?))
  (values 1.0 (sqrt (+ (* a a) (* (car b) (car b))))))

(magnitude-typed/number-range-contract 3.0 4.0 "a" 4.2 "b")

;; return types

(define-typed
  (magnitude-typed/return-multiple x y)
  ((-> float? float?) float? float?)
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed
  (magnitude-typed/return-proc x y)
  ((-> all-float?) float? float?)
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed
  (magnitude-typed/return-lambda x y)
  ((-> (λ (vals) (apply > vals))) number? number?)
  (values (sqrt (+ (* x x) (* y y))) x))

(define-typed
  (magnitude-typed/only-return-> x y)
  (-> float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed
  (magnitude-typed/return-> x y)
  (float? float? -> float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed
  (magnitude-typed/return->lambda x y)
  (float? float? -> (λ (x) (float? x)))
  (sqrt (+ (* x x) (* y y))))

(define-typed
  (magnitude-typed/return-multiple-> x y)
  (float? float? (-> float? float?))
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed
  (magnitude-typed/return-multiple->lambda x y)
  (float? float? (-> (λ (x) (float? x)) float?))
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed
  (magnitude-typed/return-proc-> x y)
  (float? float? (-> all-float?))
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed
  (magnitude-typed/return-proc->lambda x y)
  (float? float? (-> (λ (x) (all-float? x))))
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed
  (magnitude-typed/return-lambda-> x y)
  (number? number? (-> (λ (vals) (apply > vals))))
  (values (sqrt (+ (* x x) (* y y))) x))

(define-typed*
  (magnitude-typed*/no-return-check x y #:key foo)
  (#f float? float? #:key not)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/no-return-check-by-missing-type x y #:key foo)
  (float? float? #:key not)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/return-keyword-with-default x y #:key (foo #t))
  (float? float? float? #:key identity)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/return-rest x y #:rest r)
  (float? float? float? #:rest null?)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/return x y #:key foo)
  (float? float? float? #:key not)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/return-multiple x y #:key foo)
  ((-> float? float?) float? float? #:key not)
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed*
  (magnitude-typed*/return-proc x y #:key foo)
  ((-> all-float?) float? float? #:key not)
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed*
  (magnitude-typed*/return-> x y #:key foo)
  (float? float? #:key not -> float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/return->keyword-with-default x y #:key (foo #t))
  (float? float? #:key identity -> float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/return->rest x y #:rest r)
  (float? float? #:rest null? -> float?)
  (sqrt (+ (* x x) (* y y))))

(define-typed*
  (magnitude-typed*/return-multiple-> x y #:key foo)
  (float? float? #:key not (-> float? float?))
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed*
  (magnitude-typed*/return-proc-> x y #:key foo)
  (float? float? #:key not (-> all-float?))
  (values 1.0 (sqrt (+ (* x x) (* y y)))))

(define-typed*
  (magnitude-typed*/return-lambda-> x y)
  (number? number? (-> (λ (vals) (apply > vals))))
  (values (sqrt (+ (* x x) (* y y))) x))

(define (test-arguments proc)
  (test-begin (procedure-name proc))
  ;; no error case
  (proc 3.0 4.0)
  ;; argument type errors
  (test-error (proc "3.0" 4.0))
  (test-error (proc 3.0 "4.0"))
  (test-error (proc "3.0" "4.0"))
  (test-end (procedure-name proc)))

(test-group "test argument type checks"
  (for-each test-arguments (list
                            magnitude
                            magnitude-handtyped
                            magnitude-typed/no-return-check
                            magnitude-typed/return
                            ;; rest argument examples
                            magnitude-typed/rest-each-no-return
                            magnitude-typed/rest-one-for-all-no-return
                            magnitude-typed/rest-two-alternating-no-return
                            magnitude-typed/rest-each
                            magnitude-typed/rest-one-for-all
                            magnitude-typed/rest-two-alternating
                            magnitude-typed/rest-each-only-no-return
                            magnitude-typed/rest-one-for-all-only-no-return
                            magnitude-typed/rest-two-alternating-only-no-return
                            magnitude-typed/rest-each-ret-proc->
                            magnitude-typed/rest-one-for-all-ret-proc->
                            magnitude-typed/rest-two-alternating-ret-proc->
                            magnitude-typed/rest-each-ret-multiple->
                            magnitude-typed/rest-one-for-all-ret-multiple->
                            magnitude-typed/rest-two-alternating-ret-multiple->
                            ;; full-blown contracts
                            magnitude-typed/number-range-contract
                            ;; return check examples
                            magnitude-typed/no-return-check-by-missing-type
                            magnitude-typed/return-multiple
                            magnitude-typed/return-proc
                            magnitude-typed/return-lambda
                            magnitude-typed/return->
                            magnitude-typed/only-return->
                            magnitude-typed/return-multiple->
                            magnitude-typed/return-proc->
                            magnitude-typed/return-lambda->
                            ;; define-typed* examples
                            magnitude-typed*/no-return-check
                            magnitude-typed*/no-return-check-by-missing-type
                            magnitude-typed*/return
                            magnitude-typed*/return-keyword-with-default
                            magnitude-typed*/return-rest
                            magnitude-typed*/return-multiple
                            magnitude-typed*/return-proc
                            magnitude-typed*/return->
                            magnitude-typed*/return->keyword-with-default
                            magnitude-typed*/return->rest
                            magnitude-typed*/return-multiple->
                            magnitude-typed*/return-proc->)))

(define (test-rest proc)
  (test-begin (procedure-name proc))
  ;; no error case
  (proc 3.0 4.0)
  ;; argument type errors; do not test the first argument, because that may be untyped
  (test-error (proc 3.0 "4.0"))
  (test-error (proc "3.0" "4.0"))
  (test-error (proc 3.0 4.0 4 4 4 4 4 4 4 4 4 "4.0"))
  (test-end (procedure-name proc)))

(test-group "test rest argument type checks"
  (for-each test-rest (list
                       magnitude-typed/rest-each-untyped-arg-no-return
                       magnitude-typed*/return->rest
                       magnitude-typed*/return-rest
                       magnitude-typed/rest-each-no-return
                       magnitude-typed/rest-one-for-all-no-return
                       magnitude-typed/rest-two-alternating-no-return
                       magnitude-typed/rest-each
                       magnitude-typed/rest-one-for-all
                       magnitude-typed/rest-two-alternating
                       magnitude-typed/rest-each-only-no-return
                       magnitude-typed/rest-one-for-all-only-no-return
                       magnitude-typed/rest-two-alternating-only-no-return
                       magnitude-typed/rest-each-ret-proc->
                       magnitude-typed/rest-one-for-all-ret-proc->
                       magnitude-typed/rest-two-alternating-ret-proc->
                       magnitude-typed/rest-each-ret-multiple->
                       magnitude-typed/rest-one-for-all-ret-multiple->
                       magnitude-typed/rest-two-alternating-ret-multiple->)))

;; All permutations of possible type check definitions

;; type definition:
;; - arguments
;;   - no argument
;;   - single argument
;;   - multiple arguments

(define-typed (an) () #f)
(define-typed (as a) (float?) #f)
(define-typed (am a b) (float? string?) #f)

;; - rest
;;   - no rest types
;;   - single rest type
;;   - check all rest types with procedure
;;   - circular rest types

(define-typed (rn . r) () #f)
(define-typed (rs . r) (:: float?) #f)
(define-typed (rp . r) ((:: all-float?)) #f)
(define-typed (rc . r) ((:: float? string?)) #f)

;; - return
;;   - no return type
;;   - single return type
;;   - check all return types with procedure
;;   - multiple return types (fixed number)

(define-typed (tn) () #f)
(define-typed (ts) (-> float?) 1.)
(define-typed (tp) ((-> all-float?)) (values 1. 1.))
(define-typed (tm) ((-> float? string?)) (values 1. "a"))

;; body
;; - correct single return type
;; - wrong single return type
;; - correct number of multiple return types
;; - wrong number of multiple return types
;; - correct number of multiple return types, but one wrong type
;; - wrong number of multiple return types, but one wrong type

(define-typed (crs) (-> float?) 1.)
(define-typed (frs) (-> float?) "a")
(define-typed (crp) ((-> all-float?)) (values 1. 1.))
(define-typed (f1rp) ((-> all-float?)) (values "a" 1.))
(define-typed (f2rp) ((-> all-float?)) (values 1. "a"))
(define-typed (crm) ((-> float? string?)) (values 1. "a"))
(define-typed (f1rm) ((-> float? string?)) (values "a" 1.))
(define-typed (f2rm) ((-> float? string?)) (values 1. "a"))

;;; permutations

;; args + rest

(define-typed (as-rn a . r) (float?) #f)
(define-typed (as-rs a . r) (float? :: float?) #f)
(define-typed (as-rp a . r) (float? (:: all-float?)) #f)
(define-typed (as-rc a . r) (float? (:: float? string?)) #f)

(define-typed (am-rn a b . r) (float? string?) #f)
(define-typed (am-rs a b . r) (float? string? :: float?) #f)
(define-typed (am-rp a b . r) (float? string? (:: all-float?)) #f)
(define-typed (am-rc a b . r) (float? string? (:: float? string?)) #f)

;; args + ret

(define-typed (as-ts a) (float? -> float?) 1.)
(define-typed (as-tp a) (float? (-> all-float?)) (values 1. 1.))
(define-typed (as-tm a) (float? (-> float? string?)) (values 1. "a"))

(define-typed (am-ts a b) (float? string? -> float?) 1.)
(define-typed (am-tp a b) (float? string? (-> all-float?)) (values 1. 1.))
(define-typed (am-tm a b) (float? string? (-> float? string?)) (values 1. "a"))

;; rest + ret

(define-typed (rs-ts . r) (:: float? -> float?) 1.)
(define-typed (rs-tp . r) (:: float? (-> all-float?)) (values 1.))
(define-typed (rs-tm . r) (:: float? (-> float? string?)) (values 1. "a"))

(define-typed (rp-ts . r) ((:: all-float?) -> float?) 1.)
(define-typed (rp-tp . r) ((:: all-float?) (-> all-float?)) 1.)
(define-typed (rp-tm . r) ((:: all-float?) (-> float? string?)) (values 1. "a"))

(define-typed (rc-ts . r) ((:: float? string?) -> float?) 1.)
(define-typed (rc-tp . r) ((:: float? string?) (-> all-float?)) (values 1. 1.))
(define-typed (rc-tm . r) ((:: float? string?) (-> float? string?)) (values 1. "a"))

;; args + rest + ret

(define-typed (as-rn-ts a . r) (float? -> float?) 1.)
(define-typed (as-rn-tp a . r) (float? (-> all-float?)) (values 1. 1.))
(define-typed (as-rn-tm a . r) (float? (-> float? string?)) (values 1. "a"))

(define-typed (as-rs-ts a . r) (float? :: float? -> float?) 1.)
(define-typed (as-rs-tp a . r) (float? :: float? (-> all-float?)) (values 1. 1.))
(define-typed (as-rs-tm a . r) (float? :: float? (-> float? string?)) (values 1. "a"))

(define-typed (as-rp-ts a . r) (float? (:: all-float?) -> float?) 1.)
(define-typed (as-rp-tp a . r) (float? (:: all-float?) (-> all-float?)) (values 1. 1.))
(define-typed (as-rp-tm a . r) (float? (:: all-float?) (-> float? string?)) (values 1. "a"))

(define-typed (as-rc-ts a . r) (float? (:: float? string?) -> float?) 1.)
(define-typed (as-rc-tp a . r) (float? (:: float? string?) (-> all-float?)) (values 1. 1.))
(define-typed (as-rc-tm a . r) (float? (:: float? string?) (-> float? string?)) (values 1. "a"))

(define-typed (am-rn-ts a b . r) (float? string? -> float?) 1.)
(define-typed (am-rn-tp a b . r) (float? string? (-> all-float?)) (values 1. 1.))
(define-typed (am-rn-tm a b . r) (float? string? (-> float? string?)) (values 1. "a"))

(define-typed (am-rs-ts a b . r) (float? string? :: float? -> float?) 1.)
(define-typed (am-rs-tp a b . r) (float? string? :: float? (-> all-float?)) (values 1. 1.))
(define-typed (am-rs-tm a b . r) (float? string? :: float? (-> float? string?)) (values 1. "a"))

(define-typed (am-rp-ts a b . r) (float? string? (:: all-float?) -> float?) 1.)
(define-typed (am-rp-tp a b . r) (float? string? (:: all-float?) (-> all-float?)) (values 1. 1.))
(define-typed (am-rp-tm a b . r) (float? string? (:: all-float?) (-> float? string?)) (values 1. "a"))

(define-typed (am-rc-ts a b . r) (float? string? (:: float? string?) -> float?) 1.)
(define-typed (am-rc-tp a b . r) (float? string? (:: float? string?) (-> all-float?)) (values 1. 1.))
(define-typed (am-rc-tm a b . r) (float? string? (:: float? string?) (-> float? string?)) (values 1. "a"))

;; usage:
;; - arguments
;;   - no argument
;;   - correct argument number, correct types
;;   - wrong argument number, correct types
;;   - correct argument number, wrong types
;;   - wrong argument number, wrong types
;;   - correct arguments that cause a wrong return type (for ranges)
;; - rest
;;   - no rest
;;   - single rest, correct type
;;   - multiple rest, correct types
;;   - single rest, wrong type
;;   - multiple rest, wrong types


;;; all lambda-typed forms


;; type definition:
;; - arguments
;;   - no argument
;;   - single argument
;;   - multiple arguments

(lambda-typed () () #f)
(lambda-typed (a) (float?) #f)
(lambda-typed (a b) (float? string?) #f)

;; - rest
;;   - no rest types
;;   - single rest type
;;   - check all rest types with procedure
;;   - circular rest types

; (lambda-typed (. r) () #f)
; (lambda-typed (. r) (:: float?) #f)
; (lambda-typed (. r) ((:: all-float?)) #f)
; (lambda-typed (. r) ((:: float? string?)) #f)

;; - return
;;   - no return type
;;   - single return type
;;   - check all return types with procedure
;;   - multiple return types (fixed number)

(lambda-typed () () #f)
(lambda-typed () (-> float?) 1.)
(lambda-typed () ((-> all-float?)) (values 1. 1.))
(lambda-typed () ((-> float? string?)) (values 1. "a"))

;; body
;; - correct single return type
;; - wrong single return type
;; - correct number of multiple return types
;; - wrong number of multiple return types
;; - correct number of multiple return types, but one wrong type
;; - wrong number of multiple return types, but one wrong type

(lambda-typed () (-> float?) 1.)
(lambda-typed () (-> float?) "a")
(lambda-typed () ((-> all-float?)) (values 1. 1.))
(lambda-typed () ((-> all-float?)) (values "a" 1.))
(lambda-typed () ((-> all-float?)) (values 1. "a"))
(lambda-typed () ((-> float? string?)) (values 1. "a"))
(lambda-typed () ((-> float? string?)) (values "a" 1.))
(lambda-typed () ((-> float? string?)) (values 1. "a"))

;;; permutations

;; args + rest

; (lambda-typed (a . r) (float?) #f)
; (lambda-typed (a . r) (float? :: float?) #f)
; (lambda-typed (a . r) (float? (:: all-float?)) #f)
; (lambda-typed (a . r) (float? (:: float? string?)) #f)
; 
; (lambda-typed (a b . r) (float? string?) #f)
; (lambda-typed (a b . r) (float? string? :: float?) #f)
; (lambda-typed (a b . r) (float? string? (:: all-float?)) #f)
; (lambda-typed (a b . r) (float? string? (:: float? string?)) #f)
; 
;; args + ret

(lambda-typed (a) (float? -> float?) 1.)
(lambda-typed (a) (float? (-> all-float?)) (values 1. 1.))
(lambda-typed (a) (float? (-> float? string?)) (values 1. "a"))

(lambda-typed (a b) (float? string? -> float?) 1.)
(lambda-typed (a b) (float? string? (-> all-float?)) (values 1. 1.))
(lambda-typed (a b) (float? string? (-> float? string?)) (values 1. "a"))

;; rest + ret

; (lambda-typed (. r) (:: float? -> float?) 1.)
; (lambda-typed (. r) (:: float? (-> all-float?)) (values 1.))
; (lambda-typed (. r) (:: float? (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (. r) ((:: all-float?) -> float?) 1.)
; (lambda-typed (. r) ((:: all-float?) (-> all-float?)) 1.)
; (lambda-typed (. r) ((:: all-float?) (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (. r) ((:: float? string?) -> float?) 1.)
; (lambda-typed (. r) ((:: float? string?) (-> all-float?)) (values 1. 1.))
; (lambda-typed (. r) ((:: float? string?) (-> float? string?)) (values 1. "a"))

;; args + rest + ret

; (lambda-typed (a . r) (float? -> float?) 1.)
; (lambda-typed (a . r) (float? (-> all-float?)) (values 1. 1.))
; (lambda-typed (a . r) (float? (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (a . r) (float? :: float? -> float?) 1.)
; (lambda-typed (a . r) (float? :: float? (-> all-float?)) (values 1. 1.))
; (lambda-typed (a . r) (float? :: float? (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (a . r) (float? (:: all-float?) -> float?) 1.)
; (lambda-typed (a . r) (float? (:: all-float?) (-> all-float?)) (values 1. 1.))
; (lambda-typed (a . r) (float? (:: all-float?) (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (a . r) (float? (:: float? string?) -> float?) 1.)
; (lambda-typed (a . r) (float? (:: float? string?) (-> all-float?)) (values 1. 1.))
; (lambda-typed (a . r) (float? (:: float? string?) (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (a b . r) (float? string? -> float?) 1.)
; (lambda-typed (a b . r) (float? string? (-> all-float?)) (values 1. 1.))
; (lambda-typed (a b . r) (float? string? (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (a b . r) (float? string? :: float? -> float?) 1.)
; (lambda-typed (a b . r) (float? string? :: float? (-> all-float?)) (values 1. 1.))
; (lambda-typed (a b . r) (float? string? :: float? (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (a b . r) (float? string? (:: all-float?) -> float?) 1.)
; (lambda-typed (a b . r) (float? string? (:: all-float?) (-> all-float?)) (values 1. 1.))
; (lambda-typed (a b . r) (float? string? (:: all-float?) (-> float? string?)) (values 1. "a"))
; 
; (lambda-typed (a b . r) (float? string? (:: float? string?) -> float?) 1.)
; (lambda-typed (a b . r) (float? string? (:: float? string?) (-> all-float?)) (values 1. 1.))
; (lambda-typed (a b . r) (loat? string? (:: float? string?) (-> float? string?)) (values 1. "a"))
