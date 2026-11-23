#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Dynamic-pattern and macro-fallback benchmarks.
#!r6rs

(import (rnrs (6)) (only (chezscheme) cpu-time) (ufo regexp) (ufo regexp static))

(define (now) (/ (cpu-time) 1000.0))
(define (bench name thunk)
  (thunk)
  (let* ((reps 100) (t0 (now)))
    (let loop ((i reps)) (unless (zero? i) (thunk) (loop (- i 1))))
    (display name) (display "\t") (write (/ (- (now) t0) reps)) (newline)))

(define email-text
  (let loop ((i 0) (acc '()))
    (if (= i 3000)
        (list->string (reverse acc))
        (loop (+ i 1) (append (string->list "user@example.com ") acc)))))

(define scan-pattern "[a-z]+@[a-z]+\\.com")
(define group-pattern "([a-z]+)@([a-z]+\\.com)")
(define precompiled-group (regexp group-pattern))

(bench "runtime scan      "
       (lambda () (regexp-fold scan-pattern (lambda (m n) (+ n 1)) 0 email-text)))
(bench "rx fallback scan  "
       (lambda () (rx-fold scan-pattern (lambda (m n) (+ n 1)) 0 email-text)))
(bench "macro scan        "
       (lambda () (rx-fold "[a-z]+@[a-z]+\\.com" (lambda (m n) (+ n 1)) 0 email-text)))
(bench "runtime groups    "
       (lambda () (regexp-fold group-pattern (lambda (m n) (+ n 1)) 0 email-text)))
(bench "precompiled groups"
       (lambda () (regexp-fold precompiled-group (lambda (m n) (+ n 1)) 0 email-text)))
(bench "rx fallback groups"
       (lambda () (rx-fold group-pattern (lambda (m n) (+ n 1)) 0 email-text)))
(bench "macro groups      "
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)" (lambda (m n) (+ n 1)) 0 email-text)))
