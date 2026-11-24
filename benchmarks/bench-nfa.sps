#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Optional Pike NFA: linear-time failures and ordinary-scan overhead.
#!r6rs

(import (rnrs (6)) (only (chezscheme) cpu-time) (ufo regexp))

(define (now) (/ (cpu-time) 1000.0))
(define (bench name thunk)
  (thunk)
  (let* ((reps 30) (t0 (now)))
    (let loop ((i reps)) (unless (zero? i) (thunk) (loop (- i 1))))
    (display name) (display "\t") (write (/ (- (now) t0) reps)) (newline)))

(define (nfa-regexp pattern)
  (parameterize ((regexp-use-nfa #t))
    (regexp pattern)))

(define dangerous (string-append (make-string 2000 #\a) "b"))
(define nested-nfa (nfa-regexp "(?:a+)+$"))
(define alt-nfa (nfa-regexp "(?:a|aa)+$"))

(define words
  (let loop ((i 0) (parts '()))
    (if (= i 1000)
        (apply string-append (reverse parts))
        (loop (+ i 1) (cons "quick brown fox " parts)))))
(define scan-default (regexp "[a-z]+"))
(define scan-nfa (nfa-regexp "[a-z]+"))

(bench "nfa nested failure" (lambda () (regexp-match? nested-nfa dangerous)))
(bench "nfa alt failure" (lambda () (regexp-match? alt-nfa dangerous)))
(bench "default safe scan"
       (lambda () (regexp-fold scan-default (lambda (m n) (+ n 1)) 0 words)))
(bench "nfa safe scan"
       (lambda () (regexp-fold scan-nfa (lambda (m n) (+ n 1)) 0 words)))
