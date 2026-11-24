;; -*- mode: scheme; coding: utf-8 -*-
;; Public API for ufo-regexp.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp)
  (export
    ;; construction
    regexp regexp?
    ;; matching
    regexp-match regexp-match?
    regexp-match-start regexp-match-end regexp-match-submatch
    regexp-match-names regexp-match-count
    ;; whole-text utilities
    regexp-replace regexp-replace-all regexp-split regexp-fold
    ;; engine control
    regexp-backtrack-limit regexp-use-nfa
    ;; conditions
    &regexp-error &regexp-parse-error &regexp-backtrack-limit
    make-regexp-error make-regexp-parse-error make-regexp-backtrack-limit
    regexp-error? regexp-parse-error? regexp-backtrack-limit?)
  (import (rnrs (6))
          (ufo regexp ast)
          (ufo regexp parse)
          (ufo regexp sre)
          (ufo regexp engine))

;;; ------------------------------------------------------------------
;;; Construction
;;; ------------------------------------------------------------------

(define regexp? regexp-obj?)

(define (regexp pattern)
  (cond
    ((regexp-obj? pattern) pattern)
    ((string? pattern)
     (let-values (((ast ngroups names) (parse-string pattern)))
       (let-values (((matcher prefix required) (compile-ast ast ngroups names)))
         (make-regexp-obj pattern ngroups names
                          (make-searcher matcher ngroups prefix
                                         (leading-anchor ast) required)))))
    ((or (symbol? pattern) (char? pattern) (pair? pattern))
     (let-values (((ast ngroups names) (sre->ast pattern)))
       (let-values (((matcher prefix required) (compile-ast ast ngroups names)))
         (make-regexp-obj pattern ngroups names
                          (make-searcher matcher ngroups prefix
                                         (leading-anchor ast) required)))))
    (else
     (assertion-violation 'regexp "not a regexp pattern" pattern))))

;;; ------------------------------------------------------------------
;;; Matching
;;; ------------------------------------------------------------------

(define (regexp-match pattern text . maybe-start)
  (unless (string? text)
    (assertion-violation 'regexp-match "text must be a string" text))
  (let ((re (regexp pattern))
        (start (if (null? maybe-start) 0 (car maybe-start))))
    (let ((r ((regexp-obj-matcher re) text start)))
      (and r
           ;; group 0 holds (match-start . match-end)
           (make-match-obj text (car (vector-ref (cdr r) 0)) (car r)
                           (cdr r) (regexp-obj-names re))))))

(define (regexp-match? pattern text . maybe-start)
  (unless (string? text)
    (assertion-violation 'regexp-match? "text must be a string" text))
  (let ((re (regexp pattern))
        (start (if (null? maybe-start) 0 (car maybe-start))))
    (and ((regexp-obj-matcher re) text start) #t)))

(define (%group-index m group)
  (let ((idx (resolve-group-index (match-obj-names m) group)))
    (unless (and idx (< idx (vector-length (match-obj-groups m))))
      (assertion-violation 'regexp-match "no such group" group))
    idx))

(define (%group m group)
  (vector-ref (match-obj-groups m) (%group-index m group)))

(define (regexp-match-start m . maybe-group)
  (let ((g (%group m (if (null? maybe-group) 0 (car maybe-group)))))
    (and g (car g))))

(define (regexp-match-end m . maybe-group)
  (let ((g (%group m (if (null? maybe-group) 0 (car maybe-group)))))
    (and g (cdr g))))

(define (regexp-match-submatch m . maybe-group)
  (let ((g (%group m (if (null? maybe-group) 0 (car maybe-group)))))
    (and g (substring (match-obj-text m) (car g) (cdr g)))))

(define (regexp-match-count m)
  (vector-length (match-obj-groups m)))

(define (regexp-match-names m)
  (map car (match-obj-names m)))

;;; ------------------------------------------------------------------
;;; Helpers
;;; ------------------------------------------------------------------

(define (substring-to-end text start)
  (substring text start (string-length text)))

;;; ------------------------------------------------------------------
;;; Substitution templates
;;; ------------------------------------------------------------------

;; subst may be:
;;   - a string: supports \\, \0, \1..\9, \k<name>
;;   - a procedure: called with the match object
(define (expand-subst subst m)
  (cond
    ((procedure? subst) (subst m))
    ((string? subst) (expand-template subst m))
    (else (assertion-violation 'regexp-replace
                               "substitution must be a string or procedure"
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
                   ;; \k<name>; skip "\k<"
                   (let scan ((j (+ i 3)) (acc '()))
                     (cond ((>= j n)
                            (assertion-violation 'regexp-replace
                                                 "bad \\k<name> in template"))
                           ((char=? (string-ref tmpl j) #\>)
                            (let* ((name (string->symbol
                                          (list->string (reverse acc))))
                                   (s (regexp-match-submatch m name)))
                              (unless s
                                (assertion-violation 'regexp-replace
                                                     "unknown group in template"
                                                     name))
                              (loop (+ j 1)
                                    (append (reverse (string->list s)) chars))))
                           (else (scan (+ j 1) (cons (string-ref tmpl j) acc))))))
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

;;; ------------------------------------------------------------------
;;; replace / split / fold
;;; ------------------------------------------------------------------

(define (regexp-replace pattern text subst)
  (let ((m (regexp-match pattern text)))
    (if (not m)
        text
        (string-append
         (substring text 0 (match-obj-start m))
         (expand-subst subst m)
         (substring-to-end text (match-obj-end m))))))

(define (regexp-replace-all pattern text subst)
  (let ((re (regexp pattern)))
    (let loop ((fstart 0) (from 0) (parts '()))
      (let ((m (regexp-match re text from)))
        (if (not m)
            (apply string-append
                   (reverse (cons (substring-to-end text fstart) parts)))
            (let ((ms (match-obj-start m))
                  (me (match-obj-end m)))
              (if (= ms me)
                  ;; zero-length match: consume one char to make progress
                  (if (< ms (string-length text))
                      (loop (+ ms 1) (+ ms 1)
                            (cons (expand-subst subst m)
                                  (cons (substring text fstart (+ ms 1))
                                        parts)))
                      (apply string-append
                             (reverse (cons (expand-subst subst m)
                                            (cons (substring text fstart ms)
                                                  parts)))))
                  (loop me me
                        (cons (expand-subst subst m)
                              (cons (substring text fstart ms)
                                    parts))))))))))

(define (regexp-split pattern text)
  ;; Zero-length matches are not treated as delimiters.
  (let ((re (regexp pattern)))
    (let loop ((fstart 0) (from 0) (acc '()))
      (let ((m (regexp-match re text from)))
        (cond
          ((not m)
           (reverse (cons (substring-to-end text fstart) acc)))
          ((= (match-obj-start m) (match-obj-end m))
           ;; zero-length match: ignore, advance search
           (loop fstart (+ (match-obj-end m) 1) acc))
          (else
           (loop (match-obj-end m)
                 (match-obj-end m)
                 (cons (substring text fstart (match-obj-start m)) acc))))))))

(define (regexp-fold pattern kons knil text)
  (let ((re (regexp pattern)))
    (let loop ((from 0) (acc knil))
      (let ((m (regexp-match re text from)))
        (if (not m)
            acc
            (loop (if (= (match-obj-start m) (match-obj-end m))
                      (+ (match-obj-end m) 1)
                      (match-obj-end m))
                  (kons m acc)))))))

)
