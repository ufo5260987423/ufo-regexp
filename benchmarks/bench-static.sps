#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Macro-only code generation benchmarks.
#!r6rs

(import (rnrs (6)) (only (chezscheme) cpu-time) (ufo regexp static))

(define (now) (/ (cpu-time) 1000.0))
(define (bench name thunk . expected)
  (let ((result (thunk)))
    (when (pair? expected)
      (unless (equal? result (car expected))
        (error 'bench "unexpected result" name result (car expected)))))
  (let* ((reps 30) (t0 (now)))
    (let loop ((i reps)) (unless (zero? i) (thunk) (loop (- i 1))))
    (display name) (display "\t") (write (/ (- (now) t0) reps)) (newline)))

(define (repeated-text n s)
  (let loop ((i 0) (parts '()))
    (if (= i n)
        (apply string-append (reverse parts))
        (loop (+ i 1) (cons s parts)))))

(define digits-text
  (let loop ((i 0) (parts '()))
    (if (= i 8000)
        (apply string-append (reverse parts))
        (loop (+ i 1) (cons (string-append (number->string (* i 37)) ";") parts)))))

(define words-text
  (let ((words '("the" "quick" "brown" "fox" "jumps" "over" "lazy" "dog"
                 "alpha" "beta" "gamma" "delta" "epsilon" "zeta")))
    (let loop ((i 0) (acc '()))
      (if (= i 20000)
          (list->string (reverse acc))
          (loop (+ i 1)
                (append (reverse (string->list (list-ref words (mod i 14))))
                        (cons #\space acc)))))))

(define alternation-text (repeated-text 1000 "alpha beta gamma alpine "))
(define email-text (repeated-text 3000 "user@example.com "))
(define reversed-email (list->string (reverse (string->list email-text))))
(define ref-text (repeated-text 2000 "word word "))
(define nested-words email-text)
(define dfa-miss-text (make-string 20000 #\a))
(define ci-periodic-text (string-append (make-string 100 #\a) "ABcAa"))
(define atomic-text (repeated-text 1000 "abc"))
(define greek-text (repeated-text 5000 "αβγ "))
(define lookbehind-text (repeated-text 3000 "foobar "))
(define conditional-text (repeated-text 3000 "bd "))
(define balanced-text (repeated-text 1000 "(a(b)c)"))
(define prune-text (repeated-text 1000 "acxac\n"))

(define haystack
  (string-append (make-string 50000 #\x) "needle" (make-string 50000 #\x)))

(bench "macro lit-search "
       (lambda () (rx-match? "needle" haystack)) #t)
(bench "macro lit-anchor "
       (lambda () (rx-match? "^abcdefghijklmnopqrstuvwxyz0123456789$" words-text)) #f)
(bench "macro \\d+ fold   "
       (lambda () (rx-fold "\\d+" (lambda (m n) (+ n 1)) 0 digits-text)) 8000)
(bench "macro [a-z]+ fold"
       (lambda () (rx-fold "[a-z]+" (lambda (m n) (+ n 1)) 0 words-text)) 20000)
(bench "macro literal alt"
       (lambda () (rx-fold "(?:alpha|alpine|beta|gamma)"
                           (lambda (m n) (+ n 1)) 0 alternation-text)) 4000)
(bench "macro email scan "
       (lambda () (rx-fold "[a-z]+@[a-z]+\\.com"
                           (lambda (m n) (+ n 1)) 0 email-text)) 3000)
(bench "macro email fold "
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)"
                           (lambda (m n) (+ n 1)) 0 email-text)) 3000)
(bench "macro email spans"
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)"
                           (lambda (m n)
                             (+ n (- (regexp-match-end m 1)
                                     (regexp-match-start m 1))))
                           0 email-text)) 12000)
(bench "macro email substr"
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)"
                           (lambda (m n)
                             (+ n (string-length (regexp-match-submatch m 1))))
                           0 email-text)) 12000)
(bench "macro email miss "
       (lambda () (rx-fold "[a-z]+@[a-z]+\\.com"
                           (lambda (m n) (+ n 1)) 0 reversed-email)) 0)
(bench "macro miss groups"
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)"
                           (lambda (m n) (+ n 1)) 0 reversed-email)) 0)
(bench "macro backref    "
       (lambda () (rx-fold "(\\w+) \\1" (lambda (m n) (+ n 1)) 0 ref-text)) 2000)
(bench "macro lookahead  "
       (lambda () (rx-fold "user(?=@)" (lambda (m n) (+ n 1)) 0 nested-words)) 3000)
(bench "macro required-str"
       (lambda ()
         (rx-match? "(x+x+)+needle"
                    (string-append (make-string 22 #\x) "needl"))) #f)
(bench "macro DFA miss   "
       (lambda () (rx-match? "(a|aa)+b|c" dfa-miss-text)) #f)
(bench "macro Unicode \\p{sc}"
       (lambda () (rx-count "\\p{Script=Greek}+" greek-text)) 5000)
(bench "macro lookbehind "
       (lambda () (rx-count "(?<=foo)bar" lookbehind-text)) 3000)
(bench "macro caseless   "
       (lambda () (rx-match? "(?i)needle" haystack)) #t)
(bench "macro caseless miss"
       (lambda () (rx-match? "(?i)needlf" haystack)) #f)
(bench "macro caseless KMP "
       (lambda () (rx-match? "(?i)abcaa" ci-periodic-text)) #t)
(bench "macro atomic capture"
       (lambda ()
         (rx-fold "(?>a(b))c"
                  (lambda (m n)
                    (+ n (string-length (regexp-match-submatch m 1))))
                  0 atomic-text)) 1000)
(bench "macro conditional"
       (lambda () (rx-count "(a)?b(?(1)c|d)" conditional-text)) 3000)
(bench "macro recursion  "
       (lambda () (rx-count "(\\((?:[^()]|(?1))*\\))" balanced-text)) 1000)
(bench "macro PRUNE      "
       (lambda () (rx-count "^a(*PRUNE)b|ac" prune-text)) 1000)
