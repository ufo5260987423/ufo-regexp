;; -*- mode: scheme; coding: utf-8 -*-
;; Lexer generator for ufo-regexp.  (define-lexer name clause ...)
;; compiles prioritized token rules into one scanning function at
;; macro-expansion time.
;;
;;   (define-lexer next-token
;;     (("\\s+")              'skip)   ; ignored tokens
;;     (("[0-9]+")            (string->number lexeme))
;;     (("[a-zA-Z_][a-zA-Z0-9_]*") (string->symbol lexeme))
;;     ("=")                  'eq)
;;
;;   (next-token text pos) ->
;;     (values token lexeme new-pos) | #f
;;
;; Rules are tried in order; the first match wins.  Ignored tokens
;; are skipped and matching resumes after them.  When no rule
;; matches at POS, returns #f.  The action forms may reference the
;; variable LEXEME (the matched substring).
;;
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp lexer)
  (export define-lexer)
  (import (rnrs (6))
          (for (rnrs (6)) expand)
          (for (ufo regexp cgen) expand))

(define-syntax define-lexer
  (lambda (stx)
    (define (build-thunk p a)
      (let ((pd (syntax->datum p))
            (ad (syntax->datum a)))
        (datum->syntax #'define-lexer
          (lexer-rule-thunk (car pd) ad (eq? ad 'skip)))))
    (syntax-case stx ()
      ((_ name (pats action) ...)
       (with-syntax (((thunks ...) (map build-thunk #'(pats ...) #'(action ...))))
         #'(define name
             (let ((rules (vector thunks ...)))
               (lambda (text pos0)
                 (let loop ((p (max 0 pos0)))
                   (let scan ((i 0))
                     (cond ((= i (vector-length rules)) #f)
                           (else
                            (let ((r ((vector-ref rules i) text p)))
                              (cond ((not r) (scan (+ i 1)))
                                    ((eq? (car r) '%skip) (loop (cddr r)))
                                    (else (values (car r) (cadr r) (cddr r)))))))))))))))))
)
