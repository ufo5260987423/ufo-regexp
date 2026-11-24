#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Benchmark: compile-time codegen (rx-*) vs runtime engine (regexp-*).
#!r6rs

(import (rnrs (6)) (only (chezscheme) cpu-time) (ufo regexp) (ufo regexp static))

(define (now) (/ (cpu-time) 1000.0))

(define (bench name thunk)
  (thunk)
  (let* ((reps 30) (t0 (now)))
    (let loop ((i reps)) (unless (zero? i) (thunk) (loop (- i 1))))
    (display name) (display "\t") (write (/ (- (now) t0) reps)) (newline)))

(define digits-text
  (let loop ((i 0) (acc '()))
    (if (= i 8000)
        (list->string (reverse acc))
        (loop (+ i 1)
              (append (string->list (number->string (* i 37)))
                      (cons #\; acc))))))

(define words-text
  (let ((words '("the" "quick" "brown" "fox" "jumps" "over" "lazy" "dog"
                 "alpha" "beta" "gamma" "delta" "epsilon" "zeta")))
    (let loop ((i 0) (acc '()))
      (if (= i 20000)
          (list->string (reverse acc))
          (loop (+ i 1)
                (append (reverse (string->list (list-ref words (mod i 14))))
                        (cons #\space acc)))))))

(define email-text
  (let loop ((i 0) (acc '()))
    (if (= i 3000)
        (list->string (reverse acc))
        (loop (+ i 1)
              (append (string->list "user@example.com ")
                      acc)))))

(define ref-text
  (let loop ((i 0) (acc '()))
    (if (= i 2000)
        (list->string (reverse acc))
        (loop (+ i 1)
              (append (string->list "word word ")
                      acc)))))

(define nested-words
  (let loop ((i 0) (acc '()))
    (if (= i 3000)
        (list->string (reverse acc))
        (loop (+ i 1)
              (append (string->list "user")
                      (cons #\@
                            (append (string->list "example.com ")
                                    acc)))))))

;; literal cases (macro path: rx-match?)
(define haystack
  (string-append (make-string 50000 #\x) "needle" (make-string 50000 #\x)))

(bench "runtime lit-search "
       (lambda () (regexp-match? "needle" haystack)))
(bench "macro   lit-search "
       (lambda () (rx-match? "needle" haystack)))
(bench "runtime lit-anchor "
       (lambda () (regexp-match? "^abcdefghijklmnopqrstuvwxyz0123456789$" words-text)))
(bench "macro   lit-anchor "
       (lambda () (rx-match? "^abcdefghijklmnopqrstuvwxyz0123456789$" words-text)))

(bench "runtime \\d+ fold   "
       (lambda () (regexp-fold "\\d+" (lambda (m n) (+ n 1)) 0 digits-text)))
(bench "macro   \\d+ fold   "
       (lambda () (rx-fold "\\d+" (lambda (m n) (+ n 1)) 0 digits-text)))
(bench "runtime [a-z]+ fold"
       (lambda () (regexp-fold "[a-z]+" (lambda (m n) (+ n 1)) 0 words-text)))
(bench "macro   [a-z]+ fold"
       (lambda () (rx-fold "[a-z]+" (lambda (m n) (+ n 1)) 0 words-text)))
(bench "runtime email scan "
       (lambda () (regexp-fold "[a-z]+@[a-z]+\\.com"
                               (lambda (m n) (+ n 1)) 0 email-text)))
(bench "macro   email scan "
       (lambda () (rx-fold "[a-z]+@[a-z]+\\.com"
                           (lambda (m n) (+ n 1)) 0 email-text)))
(bench "runtime email fold "
       (lambda () (regexp-fold "([a-z]+)@([a-z]+\\.com)"
                               (lambda (m n) (+ n 1)) 0 email-text)))
(bench "macro   email fold "
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)"
                           (lambda (m n) (+ n 1)) 0 email-text)))
(bench "runtime email read "
       (lambda () (regexp-fold "([a-z]+)@([a-z]+\\.com)"
                               (lambda (m n)
                                 (regexp-match-submatch m 1)
                                 (+ n 1))
                               0 email-text)))
(bench "macro   email read "
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)"
                           (lambda (m n)
                             (regexp-match-submatch m 1)
                             (+ n 1))
                           0 email-text)))
(bench "runtime backref    "
       (lambda () (regexp-fold "(\\w+) \\1" (lambda (m n) (+ n 1)) 0 ref-text)))
(bench "macro   backref    "
       (lambda () (rx-fold "(\\w+) \\1" (lambda (m n) (+ n 1)) 0 ref-text)))
(bench "runtime lookahead  "
       (lambda () (regexp-fold "user(?=@)" (lambda (m n) (+ n 1)) 0 nested-words)))
(bench "macro   lookahead  "
       (lambda () (rx-fold "user(?=@)" (lambda (m n) (+ n 1)) 0 nested-words)))

(bench "runtime required-str"
       (lambda ()
         (regexp-match? "(x+x+)+needle"
                        (string-append (make-string 22 #\x) "needl"))))
(bench "macro   required-str"
       (lambda ()
         (rx-match? "(x+x+)+needle"
                    (string-append (make-string 22 #\x) "needl"))))
