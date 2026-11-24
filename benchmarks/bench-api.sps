#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Static regexp objects, result-mode specialization, and lexer dispatch.
#!r6rs

(import (rnrs (6)) (only (chezscheme) cpu-time)
        (ufo regexp) (ufo regexp static) (ufo regexp lexer))

(define (now) (/ (cpu-time) 1000.0))
(define (bench name thunk reps)
  (thunk)
  (let ((t0 (now)))
    (let loop ((i reps)) (unless (zero? i) (thunk) (loop (- i 1))))
    (display name) (display "\t") (write (/ (- (now) t0) reps)) (newline)))

(define email-text
  (let loop ((i 0) (acc '()))
    (if (= i 3000)
        (list->string (reverse acc))
        (loop (+ i 1) (append (string->list "user@example.com ") acc)))))
(define-static-regexp static-email "([a-z]+)@([a-z]+\\.com)")

(bench "rx-fold email count"
       (lambda () (rx-fold "[a-z]+@[a-z]+\\.com"
                           (lambda (m n) (+ n 1)) 0 email-text)) 100)
(bench "rx-count email"
       (lambda () (rx-count "[a-z]+@[a-z]+\\.com" email-text)) 100)
(bench "static object groups"
       (lambda () (regexp-fold static-email (lambda (m n) (+ n 1)) 0 email-text)) 100)
(bench "rx-fold groups"
       (lambda () (rx-fold "([a-z]+)@([a-z]+\\.com)"
                           (lambda (m n) (+ n 1)) 0 email-text)) 100)

(define no-match (make-string 100000 #\x))
(define-rx full-digit-searcher "[0-9]+")
(bench "full boolean no-match"
       (lambda () (and (full-digit-searcher no-match 0) #t)) 300)
(bench "specialized no-match"
       (lambda () (rx-match? "[0-9]+" no-match)) 300)

(define-lexer next-token
  (("\\s+") 'skip)
  (("if") 'if)
  (("else") 'else)
  (("let") 'let)
  (("[0-9]+") (string->number lexeme))
  (("[a-zA-Z_][a-zA-Z0-9_]*") (string->symbol lexeme))
  (("=") 'eq)
  (("\\+") 'plus))
(define lexer-text
  (let loop ((i 0) (parts '()))
    (if (= i 2000)
        (apply string-append (reverse parts))
        (loop (+ i 1) (cons "if foo = 42 else bar + 3" parts)))))
(define (tokenize)
  (let loop ((p 0) (n 0))
    (if (>= p (string-length lexer-text))
        n
        (call-with-values
            (lambda () (next-token lexer-text p))
          (lambda (token lexeme end) (loop end (+ n 1)))))))
(bench "lexer tokenize" tokenize 200)
