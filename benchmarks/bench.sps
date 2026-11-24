#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; ufo-regexp benchmark driver.
;; Prints one line per case: name <tab> seconds
#!r6rs

(import (rnrs (6)) (only (chezscheme) cpu-time) (ufo regexp))

(define (now) (/ (cpu-time) 1000.0))

(define (bench name thunk rounds)
  (thunk) ; warmup
  (let* ((reps 30)
         (run (lambda ()
                (let loop ((i reps)) (unless (zero? i) (thunk) (loop (- i 1))))))
         (t0 (now)))
    (run)
    (let ((per (/ (- (now) t0) reps)))
      (display name) (display "\t") (write per) (newline))))

;; ---- shared inputs ------------------------------------------------

(define words-text
  (let ((words '("the" "quick" "brown" "fox" "jumps" "over" "lazy" "dog"
                 "alpha" "beta" "gamma" "delta" "epsilon" "zeta")))
    (let loop ((i 0) (acc '()))
      (if (= i 20000)
          (list->string (reverse acc))
          (loop (+ i 1)
                (let ((w (list-ref words (mod i (length words)))))
                  (append (reverse (string->list w))
                          (cons #\space
                                (if (zero? (mod i 97))
                                    (cons #\newline acc)
                                    acc)))))))))

(define digits-text
  (let loop ((i 0) (acc '()))
    (if (= i 8000)
        (list->string (reverse acc))
        (loop (+ i 1)
              (append (string->list (number->string (* i 37)))
                      (cons #\; acc))))))

(define haystack
  (string-append (make-string 50000 #\x) "needle" (make-string 50000 #\x)))

(define a500 (make-string 500 #\a))
(define a1000 (make-string 1000 #\a))

(define nested-words
  (let loop ((i 0) (acc '()))
    (if (= i 3000)
        (list->string (reverse acc))
        (loop (+ i 1)
              (append (string->list "user")
                      (cons #\@
                            (append (string->list "example.com ")
                                    acc)))))))

(define ref-text
  (let loop ((i 0) (acc '()))
    (if (= i 2000)
        (list->string (reverse acc))
        (loop (+ i 1)
              (append (string->list "word")
                      (cons #\space
                            (append (string->list "word ")
                                    acc)))))))

;; ---- cases ---------------------------------------------------------

(bench "lit-anchor"
       (lambda () (regexp-match? "^abcdefghijklmnopqrstuvwxyz0123456789$" words-text))
       7)

(bench "lit-search"
       (lambda () (regexp-match? "needle" haystack))
       7)

(bench "cls-digits"
       (lambda ()
         (regexp-fold "\\d+" (lambda (m n) (+ n 1)) 0 digits-text))
       7)

(bench "cls-words"
       (lambda ()
         (regexp-fold "[a-z]+" (lambda (m n) (+ n 1)) 0 words-text))
       7)

(bench "group-extract"
       (lambda ()
         (regexp-fold "([a-z]+)@([a-z]+\\.com)"
                      (lambda (m n)
                        (regexp-match-submatch m 1)
                        (+ n 1))
                      0 nested-words))
       7)

(bench "quant-nested-match"
       (lambda () (regexp-match? "^(a+)+$" a500))
       7)

(bench "quant-nested-big"
       (lambda () (regexp-match? "^(a+)+$" a1000))
       7)

(bench "look-ahead"
       (lambda () (regexp-fold "user(?=@)" (lambda (m n) (+ n 1)) 0 nested-words))
       7)

(bench "backref"
       (lambda () (regexp-fold "(\\w+) \\1" (lambda (m n) (+ n 1)) 0 ref-text))
       7)

(bench "backref-anchored"
       (lambda () (regexp-match? "^(\\w+) \\1$" "repeat repeat"))
       7)

;; catastrophic backtracking: our limit kicks in
(bench "cat-backtrack"
       (lambda ()
         (guard (e ((regexp-backtrack-limit? e) 'limited))
           (regexp-match? "(x+x+)+y" (string-append (make-string 22 #\x) "z"))))
       3)

(bench "cat-backtrack-string"
       (lambda ()
         (regexp-match? "(x+x+)+needle"
                        (string-append (make-string 22 #\x) "needl")))
       3)
