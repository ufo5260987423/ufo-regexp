;; -*- mode: scheme; coding: utf-8 -*-
;; Compile-time regex macros for ufo-regexp.
;;
;; (rx-match "a(b+)c" text), (rx-match? pat text), (rx-fold pat kons
;; knil text): when the pattern is a literal (string or quoted SRE)
;; without named groups, the pattern is parsed and compiled to
;; specialized matcher code at macro-expansion time.  Otherwise (a
;; variable pattern, or named groups) the macro transparently falls
;; back to the runtime engine.
;;
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp static)
  (export
    ;; compile-time macros
    rx-match rx-match?
    rx-fold
    ;; everything from (ufo regexp), re-exported
    regexp regexp? regexp-match regexp-match?
    regexp-match-start regexp-match-end regexp-match-submatch
    regexp-match-names regexp-match-count
    regexp-replace regexp-replace-all regexp-split regexp-fold
    regexp-backtrack-limit
    &regexp-error &regexp-parse-error &regexp-backtrack-limit
    make-regexp-error make-regexp-parse-error make-regexp-backtrack-limit
    regexp-error? regexp-parse-error? regexp-backtrack-limit?)
  (import (rnrs (6))
          (for (rnrs (6)) expand)
          (ufo regexp)
          (ufo regexp engine)
          (for (ufo regexp cgen) expand))

(define-syntax rx-match
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (let ((searcher (gen-searcher (strip-quote (syntax->datum #'pat)))))
         (if searcher
             (with-syntax ((m (datum->syntax #'rx-match searcher))
                           (t #'text))
               #'(let ((mm m))
                   (let ((r (mm t 0)))
                     (and r
                          (let ((groups (cdr r)))
                            (make-match-obj t
                                            (car (vector-ref groups 0))
                                            (car r)
                                            groups
                                            '()))))))
             #'(regexp-match pat text))))
      ((_ pat text start)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (let ((searcher (gen-searcher (strip-quote (syntax->datum #'pat)))))
         (if searcher
             (with-syntax ((m (datum->syntax #'rx-match searcher))
                           (t #'text)
                           (s #'start))
               #'(let ((mm m))
                   (let ((r (mm t s)))
                     (and r
                          (let ((groups (cdr r)))
                            (make-match-obj t
                                            (car (vector-ref groups 0))
                                            (car r)
                                            groups
                                            '()))))))
             #'(regexp-match pat text start))))
      ((_ pat text) #'(regexp-match pat text))
      ((_ pat text start) #'(regexp-match pat text start)))))

(define-syntax rx-match?
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (let ((searcher (gen-searcher (strip-quote (syntax->datum #'pat)))))
         (if searcher
             (with-syntax ((m (datum->syntax #'rx-match? searcher))
                           (t #'text))
               #'(let ((mm m)) (and (mm t 0) #t)))
             #'(regexp-match? pat text))))
      ((_ pat text start)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (let ((searcher (gen-searcher (strip-quote (syntax->datum #'pat)))))
         (if searcher
             (with-syntax ((m (datum->syntax #'rx-match? searcher))
                           (t #'text)
                           (s #'start))
               #'(let ((mm m)) (and (mm t s) #t)))
             #'(regexp-match? pat text start))))
      ((_ pat text) #'(regexp-match? pat text))
      ((_ pat text start) #'(regexp-match? pat text start)))))

(define-syntax rx-fold
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat kons knil text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (let ((searcher (gen-searcher (strip-quote (syntax->datum #'pat)))))
         (if searcher
             (with-syntax ((m (datum->syntax #'rx-fold searcher))
                           (k #'kons)
                           (n #'knil)
                           (t #'text))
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
                                                      groups '())
                                      acc))))))))
             #'(regexp-fold pat kons knil text))))
      ((_ pat kons knil text) #'(regexp-fold pat kons knil text)))))

)
