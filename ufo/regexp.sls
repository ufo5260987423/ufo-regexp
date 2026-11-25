;; -*- mode: scheme; coding: utf-8 -*-
;; Public macro-only API for ufo-regexp.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp)
  (export
    regexp regexp?
    regexp-match regexp-match?
    regexp-match-start regexp-match-end regexp-match-submatch
    regexp-match-names regexp-match-count
    regexp-replace regexp-replace-all regexp-split regexp-fold
    regexp-backtrack-limit
    &regexp-error &regexp-parse-error &regexp-backtrack-limit
    make-regexp-error make-regexp-parse-error make-regexp-backtrack-limit
    regexp-error? regexp-parse-error? regexp-backtrack-limit?)
  (import (rnrs (6))
          (only (chezscheme) get-output-string open-output-string)
          (only (srfi :13 strings) string-index)
          (for (ufo regexp cgen) expand)
          (ufo regexp ast)
          (ufo regexp engine))

  (define regexp? regexp-obj?)

  (define (%require-regexp pattern who)
    (if (regexp-obj? pattern)
        pattern
        (assertion-violation
         who
         "dynamic patterns are unsupported; use a literal pattern with the macro API"
         pattern)))

  (define-syntax %do-match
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

  (define-syntax regexp
    (lambda (stx)
      (syntax-case stx ()
        ((_ pattern)
         (rx-literal? (strip-quote (syntax->datum #'pattern)))
         (with-syntax ((m (datum->syntax #'regexp
                            (gen-regexp-object
                             (strip-quote (syntax->datum #'pattern))))))
           #'m))
        ((_ pattern) #'(%require-regexp pattern 'regexp)))))

  (define-syntax regexp-match
    (lambda (stx)
      (syntax-case stx ()
        ((_ pattern text)
         (rx-literal? (strip-quote (syntax->datum #'pattern)))
         (call-with-values
             (lambda () (gen-searcher (strip-quote (syntax->datum #'pattern))))
           (lambda (searcher names)
             (with-syntax ((m (datum->syntax #'regexp-match searcher))
                           (t #'text)
                           (ns (datum->syntax #'regexp-match names)))
               #'(%do-match m t 0 ns)))))
        ((_ pattern text start)
         (rx-literal? (strip-quote (syntax->datum #'pattern)))
         (call-with-values
             (lambda () (gen-searcher (strip-quote (syntax->datum #'pattern))))
           (lambda (searcher names)
             (with-syntax ((m (datum->syntax #'regexp-match searcher))
                           (t #'text)
                           (s #'start)
                           (ns (datum->syntax #'regexp-match names)))
               #'(%do-match m t s ns)))))
        ((_ pattern text) #'(%regexp-match-object pattern text 0))
        ((_ pattern text start) #'(%regexp-match-object pattern text start)))))

  (define-syntax regexp-match?
    (lambda (stx)
      (syntax-case stx ()
        ((_ pattern text)
         (rx-literal? (strip-quote (syntax->datum #'pattern)))
         (with-syntax ((m (datum->syntax #'regexp-match?
                            (gen-boolean-searcher
                             (strip-quote (syntax->datum #'pattern)))))
                       (t #'text))
           #'(let ((mm m)) (and (mm t 0) #t))))
        ((_ pattern text start)
         (rx-literal? (strip-quote (syntax->datum #'pattern)))
         (with-syntax ((m (datum->syntax #'regexp-match?
                            (gen-boolean-searcher
                             (strip-quote (syntax->datum #'pattern)))))
                       (t #'text)
                       (s #'start))
           #'(let ((mm m)) (and (mm t s) #t))))
        ((_ pattern text) #'(%regexp-match?-object pattern text 0))
        ((_ pattern text start) #'(%regexp-match?-object pattern text start)))))

  (define-syntax regexp-fold
    (lambda (stx)
      (syntax-case stx ()
        ((_ pattern kons knil text)
         (rx-literal? (strip-quote (syntax->datum #'pattern)))
         (call-with-values
             (lambda ()
               (gen-fold-searcher (strip-quote (syntax->datum #'pattern))
                                  (syntax->datum #'kons)))
           (lambda (searcher names span? ngroups capture-state?)
             (with-syntax ((m (datum->syntax #'regexp-fold searcher))
                           (k #'kons)
                           (n #'knil)
                           (t #'text)
                           (ns (datum->syntax #'regexp-fold names))
                           (gs-init (datum->syntax
                                     #'regexp-fold
                                     (if capture-state?
                                         `(make-vector ,(* 2 ngroups) -1)
                                         #f)))
                           (next (datum->syntax
                                   #'regexp-fold
                                   (if (pattern-nullable?
                                        (strip-quote (syntax->datum #'pattern)))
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
                                       (k (make-match-obj t start end groups ns)
                                          acc))))))))))))
        ((_ pattern kons knil text)
         #'(%regexp-fold-object pattern kons knil text)))))

  (define-syntax regexp-replace
    (lambda (stx)
      (syntax-case stx ()
        ((_ pattern text subst)
         (and (rx-literal? (strip-quote (syntax->datum #'pattern)))
              (string? (strip-quote (syntax->datum #'subst))))
         (with-syntax ((f (datum->syntax #'regexp-replace
                            (gen-replace
                             (strip-quote (syntax->datum #'pattern))
                             (strip-quote (syntax->datum #'subst)))))
                       (t #'text))
           #'(let ((ff f)) (ff t))))
        ((_ pattern text subst)
         #'(%regexp-replace-object (regexp pattern) text subst)))))

  (define-syntax regexp-replace-all
    (lambda (stx)
      (syntax-case stx ()
        ((_ pattern text subst)
         (and (rx-literal? (strip-quote (syntax->datum #'pattern)))
              (string? (strip-quote (syntax->datum #'subst))))
         (with-syntax ((f (datum->syntax #'regexp-replace-all
                            (gen-replace-all
                             (strip-quote (syntax->datum #'pattern))
                             (strip-quote (syntax->datum #'subst)))))
                       (t #'text))
           #'(let ((ff f)) (ff t))))
        ((_ pattern text subst)
         #'(%regexp-replace-all-object (regexp pattern) text subst)))))

  (define-syntax regexp-split
    (lambda (stx)
      (syntax-case stx ()
        ((_ pattern text)
         (rx-literal? (strip-quote (syntax->datum #'pattern)))
         (with-syntax ((f (datum->syntax #'regexp-split
                            (gen-split (strip-quote (syntax->datum #'pattern)))))
                       (t #'text))
           #'(let ((ff f)) (ff t))))
        ((_ pattern text) #'(%regexp-split-object pattern text)))))

  (define (%regexp-match-object pattern text start)
    (unless (string? text)
      (assertion-violation 'regexp-match "text must be a string" text))
    (let ((re (%require-regexp pattern 'regexp-match)))
      (let ((r ((regexp-obj-matcher re) text start)))
        (and r
             (make-match-obj text (vector-ref (cdr r) 0) (car r)
                             (cdr r) (regexp-obj-names re))))))

  (define (%regexp-match?-object pattern text start)
    (unless (string? text)
      (assertion-violation 'regexp-match? "text must be a string" text))
    (let ((re (%require-regexp pattern 'regexp-match?)))
      (and ((regexp-obj-matcher re) text start) #t)))

  (define (%group-index m group)
    (let ((idx (resolve-group-index (match-obj-names m) group)))
      (unless (and idx (< (* 2 idx) (vector-length (match-obj-groups m))))
        (assertion-violation 'regexp-match "no such group" group))
      idx))

  (define (%group-start m group)
    (let ((start (vector-ref (match-obj-groups m) (* 2 (%group-index m group)))))
      (and (>= start 0) start)))

  (define (%group-end m group)
    (let* ((groups (match-obj-groups m))
           (index (* 2 (%group-index m group)))
           (start (vector-ref groups index))
           (end (vector-ref groups (+ index 1))))
      (and (>= start 0) (>= end 0) end)))

  (define (regexp-match-start m . maybe-group)
    (%group-start m (if (null? maybe-group) 0 (car maybe-group))))

  (define (regexp-match-end m . maybe-group)
    (%group-end m (if (null? maybe-group) 0 (car maybe-group))))

  (define (regexp-match-submatch m . maybe-group)
    (let* ((group (if (null? maybe-group) 0 (car maybe-group)))
           (start (%group-start m group))
           (end (%group-end m group)))
      (and start (substring (match-obj-text m) start end))))

  (define (regexp-match-count m)
    (/ (vector-length (match-obj-groups m)) 2))

  (define (regexp-match-names m)
    (map car (match-obj-names m)))

  (define (substring-to-end text start)
    (substring text start (string-length text)))

  (define (expand-subst subst m)
    (cond ((procedure? subst) (subst m))
          ((string? subst) (expand-template subst m))
          (else (assertion-violation 'regexp-replace
                                     "subst must be a string or procedure"
                                     subst))))

  (define (expand-template tmpl m)
    (let ((n (string-length tmpl)))
      (let loop ((i 0) (chars '()))
        (if (>= i n)
            (list->string (reverse chars))
            (let ((c (string-ref tmpl i)))
              (if (char=? c #\\)
                  (cond
                    ((>= (+ i 1) n)
                     (loop (+ i 1) (cons c chars)))
                    ((char=? (string-ref tmpl (+ i 1)) #\\)
                     (loop (+ i 2) (cons #\\ chars)))
                    ((char=? (string-ref tmpl (+ i 1)) #\k)
                     (let ((j (and (< (+ i 3) n)
                                   (string-index tmpl #\> (+ i 3)))))
                       (if (not j)
                           (assertion-violation 'regexp-replace
                                                "bad \\k<name> in template" tmpl)
                           (let* ((name (string->symbol
                                         (substring tmpl (+ i 3) j)))
                                  (s (regexp-match-submatch m name)))
                             (unless s
                               (assertion-violation
                                'regexp-replace "unknown group in template" name))
                             (loop (+ j 1)
                                   (append (reverse (string->list s)) chars))))))
                    ((char-numeric? (string-ref tmpl (+ i 1)))
                     (let* ((idx (- (char->integer (string-ref tmpl (+ i 1))) 48))
                            (s (regexp-match-submatch m idx)))
                       (unless s
                         (assertion-violation 'regexp-replace
                                              "group did not participate in template"
                                              idx))
                       (loop (+ i 2)
                             (append (reverse (string->list s)) chars))))
                    (else
                     (loop (+ i 1) (cons c chars))))
                  (loop (+ i 1) (cons c chars))))))))

  (define (%regexp-replace-object pattern text subst)
    (let ((m (%regexp-match-object pattern text 0)))
      (if (not m)
          text
          (string-append
           (substring text 0 (match-obj-start m))
           (expand-subst subst m)
           (substring-to-end text (match-obj-end m))))))

  (define (%regexp-replace-all-object pattern text subst)
    (unless (string? text)
      (assertion-violation 'regexp-match "text must be a string" text))
    (let ((re (%require-regexp pattern 'regexp-replace-all))
          (tlen (string-length text))
          (out (open-output-string)))
      (let loop ((fstart 0) (from 0))
        (let ((m (%regexp-match-object re text from)))
          (if (not m)
              (begin
                (put-string out text fstart (- tlen fstart))
                (get-output-string out))
              (let ((ms (match-obj-start m))
                    (me (match-obj-end m)))
                (put-string out text fstart (- ms fstart))
                (put-string out (expand-subst subst m))
                (if (= ms me)
                    (loop ms (+ ms 1))
                    (loop me me))))))))

  (define (%regexp-split-object pattern text)
    (let ((re (%require-regexp pattern 'regexp-split)))
      (let loop ((fstart 0) (from 0) (acc '()))
        (let ((m (%regexp-match-object re text from)))
          (cond
            ((not m)
             (reverse (cons (substring-to-end text fstart) acc)))
            (else
             (let ((ms (match-obj-start m))
                   (me (match-obj-end m)))
               (loop me (if (= ms me) (+ me 1) me)
                     (cons (substring text fstart ms) acc)))))))))

  (define (%regexp-fold-object pattern kons knil text)
    (let ((re (%require-regexp pattern 'regexp-fold)))
      (let loop ((from 0) (acc knil))
        (let ((m (%regexp-match-object re text from)))
          (if (not m)
              acc
              (loop (if (= (match-obj-start m) (match-obj-end m))
                        (+ (match-obj-end m) 1)
                        (match-obj-end m))
                    (kons m acc)))))))

)
