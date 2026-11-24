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
    (define (build-rule p a)
      (let ((pd (syntax->datum p))
            (ad (syntax->datum a)))
        (call-with-values
            (lambda () (lexer-rule-info (car pd) ad (eq? ad 'skip)))
          (lambda (thunk first-set nullable)
            (list (datum->syntax #'define-lexer thunk) first-set nullable)))))
    (syntax-case stx ()
      ((_ name (pats action) ...)
       (let* ((infos (map build-rule #'(pats ...) #'(action ...)))
              (thunks (map car infos))
              (first-sets (map cadr infos))
              (nullables (map caddr infos)))
         (call-with-values
             (lambda () (make-lexer-dispatch first-sets nullables))
           (lambda (dispatch default-mask eof-mask)
             (with-syntax (((thunks ...) thunks)
                           (table (datum->syntax #'define-lexer dispatch))
                           (default (datum->syntax #'define-lexer default-mask))
                           (eof (datum->syntax #'define-lexer eof-mask)))
               #'(define name
                   (let ((rules (vector thunks ...))
                         (dispatch (quote table))
                         (default-mask default)
                         (eof-mask eof))
                     (lambda (text pos0)
                       (let loop ((p (max 0 pos0)))
                         (let ((mask
                                (if (< p (string-length text))
                                    (let ((ci (char->integer (string-ref text p))))
                                      (if (< ci 256)
                                          (vector-ref dispatch ci)
                                          default-mask))
                                    eof-mask)))
                           (let scan ((i 0))
                             (cond ((= i (vector-length rules)) #f)
                                   ((not (bitwise-bit-set? mask i))
                                    (scan (+ i 1)))
                                   (else
                                    (let ((r ((vector-ref rules i) text p)))
                                      (cond ((not r) (scan (+ i 1)))
                                            ((eq? (car r) '%skip) (loop (cddr r)))
                                            (else (values (car r) (cadr r)
                                                          (cddr r)))))))))))))))))))))
)
