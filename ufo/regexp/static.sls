;; -*- mode: scheme; coding: utf-8 -*-
;; Compile-time regex macros for ufo-regexp.
;;
;; (rx-match "a(b+)c" text), (rx-match? pat text), (rx-fold pat kons
;; knil text): when the pattern is a literal (string or quoted SRE),
;; the pattern is parsed and compiled to specialized matcher code at
;; macro-expansion time.  Dynamic patterns are rejected; there is no
;; runtime regexp compiler.
;;
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp static)
  (export
    ;; compile-time macros
    rx-match rx-match? rx-match-at rx-prefix-match? rx-fold rx-count
    rx-replace rx-replace-all rx-split
    define-rx define-static-regexp
    rx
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
          (only (chezscheme) get-output-string open-output-string)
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
                                (vector-ref groups 0)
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
       (with-syntax ((m (datum->syntax #'rx-match?
                          (gen-boolean-searcher
                           (strip-quote (syntax->datum #'pat)))))
                     (t #'text))
         #'(let ((mm m)) (and (mm t 0) #t))))
      ((_ pat text start)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (with-syntax ((m (datum->syntax #'rx-match?
                          (gen-boolean-searcher
                           (strip-quote (syntax->datum #'pat)))))
                     (t #'text)
                     (s #'start))
         #'(let ((mm m)) (and (mm t s) #t))))
      ((_ pat text) #'(regexp-match? pat text))
      ((_ pat text start) #'(regexp-match? pat text start)))))

(define-syntax rx-match-at
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text pos)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-anchored-searcher
                       (strip-quote (syntax->datum #'pat))))
         (lambda (searcher names)
           (with-syntax ((m (datum->syntax #'rx-match-at searcher))
                         (t #'text)
                         (p #'pos)
                         (ns (datum->syntax #'rx-match-at names)))
             #'(%rx-do-match m t p ns)))))
      ((_ pat text pos)
       #'(let ((m (regexp-match pat text pos)))
           (and m (= (regexp-match-start m) (max 0 pos)) m))))))

(define-syntax rx-prefix-match?
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text pos)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (with-syntax ((m (datum->syntax #'rx-prefix-match?
                          (gen-anchored-boolean-searcher
                           (strip-quote (syntax->datum #'pat)))))
                     (t #'text)
                     (p #'pos))
         #'(let ((mm m)) (and (mm t p) #t))))
      ((_ pat text pos)
       #'(let ((m (regexp-match pat text pos)))
           (and m (= (regexp-match-start m) (max 0 pos)) #t))))))

(define-syntax rx-fold
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat kons knil text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda ()
             (gen-fold-searcher (strip-quote (syntax->datum #'pat))
                                (syntax->datum #'kons)))
         (lambda (searcher names span? ngroups capture-state?)
           (with-syntax ((m (datum->syntax #'rx-fold searcher))
                         (k #'kons)
                         (n #'knil)
                         (t #'text)
                         (ns (datum->syntax #'rx-fold names))
                         (gs-init (datum->syntax
                                   #'rx-fold
                                   (if capture-state?
                                       `(make-vector ,(* 2 ngroups) -1)
                                       #f)))
                         (next (datum->syntax
                                 #'rx-fold
                                 (if (pattern-nullable?
                                      (strip-quote (syntax->datum #'pat)))
                                     '(if (= start end) (+ end 1) end)
                                     'end))))
             (if span?
                 #'(let ((mm (m gs-init))
                         (start-box (make-vector 1 0)))
                     (let loop ((from 0) (acc n))
                       (let ((r (mm t from start-box)))
                         (if (not r)
                             acc
                             (let ((start (vector-ref start-box 0))
                                   (end r))
                               (loop next
                                     (k #f acc)))))))
                 #'(let ((mm (m gs-init)))
                     (let loop ((from 0) (acc n))
                       (let ((r (mm t from)))
                         (if (not r)
                             acc
                             (let* ((groups (cdr r))
                                    (start (vector-ref groups 0))
                                    (end (car r)))
                               (loop next
                                     (k (make-match-obj t start end
                                                        groups ns)
                                        acc))))))))))))
      ((_ pat kons knil text) #'(regexp-fold pat kons knil text)))))

(define-syntax rx-count
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (call-with-values
           (lambda () (gen-span-searcher (strip-quote (syntax->datum #'pat))))
         (lambda (searcher ngroups capture-state?)
           (with-syntax ((m (datum->syntax #'rx-count searcher))
                         (t #'text)
                         (gs-init (datum->syntax
                                   #'rx-count
                                   (if capture-state?
                                       `(make-vector ,(* 2 ngroups) -1)
                                       #f)))
                         (next (datum->syntax
                                 #'rx-count
                                 (if (pattern-nullable?
                                      (strip-quote (syntax->datum #'pat)))
                                     '(if (= start end) (+ end 1) end)
                                     'end))))
             #'(let ((mm (m gs-init))
                     (input t)
                     (start-box (make-vector 1 0)))
                 (let loop ((from 0) (count 0))
                   (let ((r (mm input from start-box)))
                 (if (not r)
                     count
                     (let ((start (vector-ref start-box 0))
                           (end r))
                       (loop next
                             (+ count 1)))))))))))
      ((_ pat text)
       #'(regexp-fold pat (lambda (m n) (+ n 1)) 0 text)))))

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

(define (%rx-legacy-call matcher text start)
  (let ((r (matcher text start)))
    (and r
         (let ((groups (cdr r)))
           (cons (car r)
                 (let loop ((i 0) (out '()))
                   (if (= i (vector-length groups))
                       (list->vector (reverse out))
                       (let ((start (vector-ref groups i)))
                         (loop (+ i 2)
                               (cons (if (< start 0)
                                         #f
                                         (cons start (vector-ref groups (+ i 1))))
                                     out))))))))))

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
             #'(define n
                 (lambda (text start)
                   (%rx-legacy-call m text start)))))))
      ((_ name pat) #'(define name (regexp pat))))))

(define-syntax define-static-regexp
  (lambda (stx)
    (syntax-case stx ()
      ((_ name pat)
       (rx-literal? (strip-quote (syntax->datum #'pat)))
       (with-syntax ((n #'name)
                     (m (datum->syntax #'define-static-regexp
                          (gen-regexp-object
                           (strip-quote (syntax->datum #'pat))))))
         #'(define n m)))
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
