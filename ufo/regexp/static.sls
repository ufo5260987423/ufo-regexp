;; -*- mode: scheme; coding: utf-8 -*-
;; Compile-time regex macros for ufo-regexp.
;;
;; (rx-match "a(b+)c" text), (rx-match? pat text), (rx-fold pat kons
;; knil text): when the pattern is a literal (string or quoted SRE),
;; the pattern is parsed and compiled to specialized matcher code at
;; macro-expansion time.  Variable patterns transparently fall back
;; to the runtime engine.
;;
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp static)
  (export
    ;; compile-time macros
    rx-match rx-match? rx-fold
    rx-replace rx-replace-all rx-split
    define-rx
    rx
    ;; everything from (ufo regexp), re-exported
    regexp regexp? regexp-match regexp-match?
    regexp-match-start regexp-match-end regexp-match-submatch
    regexp-match-names regexp-match-count
    regexp-replace regexp-replace-all regexp-split regexp-fold
    regexp-backtrack-limit regexp-use-nfa
    &regexp-error &regexp-parse-error &regexp-backtrack-limit
    make-regexp-error make-regexp-parse-error make-regexp-backtrack-limit
    regexp-error? regexp-parse-error? regexp-backtrack-limit?)
  (import (rnrs (6))
          (for (rnrs (6)) expand)
          (ufo regexp)
          (ufo regexp engine)
          (for (ufo regexp cgen) expand))

;; rx-match shared wrapper: m = searcher datum, t = text, s = start,
;; ns = names datum
(define-syntax %rx-do-match
  (syntax-rules ()
    ((_ m t s ns)
     (let ((mm m))
       (let ((r (mm t s)))
         (and r
              (let ((groups (cdr r)))
                (make-match-obj t
                                (car (vector-ref groups 0))
                                (car r)
                                groups
                                ns))))))))

(define-syntax rx-match
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-searcher (strip-quote (syntax->datum #'pat))))
         (lambda (searcher names)
           (with-syntax ((m (datum->syntax #'rx-match searcher))
                         (t #'text)
                         (ns (datum->syntax #'rx-match names)))
             #'(%rx-do-match m t 0 ns)))))
      ((_ pat text start)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-searcher (strip-quote (syntax->datum #'pat))))
         (lambda (searcher names)
           (with-syntax ((m (datum->syntax #'rx-match searcher))
                         (t #'text)
                         (s #'start)
                         (ns (datum->syntax #'rx-match names)))
             #'(%rx-do-match m t s ns)))))
      ((_ pat text) #'(regexp-match pat text))
      ((_ pat text start) #'(regexp-match pat text start)))))

(define-syntax rx-match?
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-searcher (strip-quote (syntax->datum #'pat))))
         (lambda (searcher names)
           (with-syntax ((m (datum->syntax #'rx-match? searcher))
                         (t #'text))
             #'(let ((mm m)) (and (mm t 0) #t))))))
      ((_ pat text start)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-searcher (strip-quote (syntax->datum #'pat))))
         (lambda (searcher names)
           (with-syntax ((m (datum->syntax #'rx-match? searcher))
                         (t #'text)
                         (s #'start))
             #'(let ((mm m)) (and (mm t s) #t))))))
      ((_ pat text) #'(regexp-match? pat text))
      ((_ pat text start) #'(regexp-match? pat text start)))))

(define-syntax rx-fold
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat kons knil text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-searcher (strip-quote (syntax->datum #'pat))))
         (lambda (searcher names)
           (with-syntax ((m (datum->syntax #'rx-fold searcher))
                         (k #'kons)
                         (n #'knil)
                         (t #'text)
                         (ns (datum->syntax #'rx-fold names)))
             #'(let ((mm m))
                 (let loop ((from 0) (acc n))
                   (let ((r (mm t from)))
                     (if (not r)
                         acc
                         (let* ((groups (cdr r))
                                (start (car (vector-ref groups 0)))
                                (end (car r)))
                           (loop (if (= start end) (+ end 1) end)
                                 (k (make-match-obj t start end
                                                    groups ns)
                                    acc)))))))))))
      ((_ pat kons knil text) #'(regexp-fold pat kons knil text)))))

(define-syntax rx-replace
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text subst)
       (and (rx-literal? (strip-quote (syntax->datum #'pat)))
            (string? (strip-quote (syntax->datum #'subst))))
       (with-syntax ((f (datum->syntax #'rx-replace
                         (gen-replace (strip-quote (syntax->datum #'pat))
                                      (strip-quote (syntax->datum #'subst)))))
                     (t #'text))
         #'(let ((ff f)) (ff t))))
      ((_ pat text subst) #'(regexp-replace pat text subst)))))

(define-syntax rx-replace-all
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text subst)
       (and (rx-literal? (strip-quote (syntax->datum #'pat)))
            (string? (strip-quote (syntax->datum #'subst))))
       (with-syntax ((f (datum->syntax #'rx-replace-all
                         (gen-replace-all (strip-quote (syntax->datum #'pat))
                                          (strip-quote (syntax->datum #'subst)))))
                     (t #'text))
         #'(let ((ff f)) (ff t))))
      ((_ pat text subst) #'(regexp-replace-all pat text subst)))))

(define-syntax rx-split
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (with-syntax ((f (datum->syntax #'rx-split
                         (gen-split (strip-quote (syntax->datum #'pat)))))
                     (t #'text))
         #'(let ((ff f)) (ff t))))
      ((_ pat text) #'(regexp-split pat text)))))

;; (define-rx name "pattern") compiles the pattern once at expansion
;; time and binds NAME to the generated searcher procedure
;;   name : (text start) -> (cons end groups) | #f
(define-syntax define-rx
  (lambda (stx)
    (syntax-case stx ()
      ((_ name pat)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-searcher (strip-quote (syntax->datum #'pat))))
         (lambda (searcher names)
           (with-syntax ((n #'name)
                         (m (datum->syntax #'define-rx searcher)))
             #'(define n m)))))
      ((_ name pat) #'(define name (regexp pat))))))

;; D: (rx `(: ,sub "suffix")) composes SRE patterns at expansion time;
;; the result is a literal pattern usable anywhere rx-match etc. accept
(define-syntax rx
  (lambda (stx)
    (syntax-case stx ()
      ((_ tmpl)
       (with-syntax ((sre (datum->syntax #'rx (rx-template->sre #'tmpl))))
         #'sre)))))

)
