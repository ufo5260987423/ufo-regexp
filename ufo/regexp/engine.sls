;; -*- mode: scheme; coding: utf-8 -*-
;; Shared records and analysis for macro-compiled ufo-regexp matchers.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp engine)
  (export
    regexp-backtrack-limit
    regexp-obj regexp-obj? make-regexp-obj
    regexp-obj-source regexp-obj-ngroups regexp-obj-names regexp-obj-matcher
    match-obj match-obj? make-match-obj
    match-obj-text match-obj-start match-obj-end
    match-obj-groups match-obj-names
    resolve-group-index
    resolve-backrefs
    literal-prefix
    caseless-literal-prefix
    leading-anchor
    catastrophe-free?
    required-string
    make-bmh-table
    make-kmp-table
    search-prefix-kmp
    make-bmh-ci-table
    make-kmp-ci-table
    search-prefix-ci-kmp)
  (import (rnrs (6))
          (only (chezscheme) make-parameter)
          (only (srfi :13 strings)
                string-concatenate-reverse string-contains)
          (ufo regexp ast))

  (define regexp-backtrack-limit (make-parameter 10000000))

  (define-record-type regexp-obj
    (fields source ngroups names matcher))

  (define-record-type match-obj
    (fields text start end groups names))

  (define (resolve-group-index names group)
    (cond ((integer? group)
           (and (>= group 0) group))
          ((symbol? group)
           (cond ((assq group names) => cdr)
                 (else #f)))
          (else #f)))

  (define (resolve-backrefs node names ngroups)
    (case (car node)
      (($epsilon $char $any $class $anchor) node)
      (($backref)
       (let ((key (cadr node)))
         (if (integer? key)
             (begin
               (when (or (< key 1) (>= key ngroups))
                 (raise-regexp-parse-error
                  "backreference refers to a non-existent group" key))
               node)
             (cond ((assq key names)
                    => (lambda (p)
                         (if (and (pair? (cddr node)) (caddr node))
                             (list '$backref (cdr p) #t)
                             (make-$backref (cdr p)))))
                   (else (raise-regexp-parse-error
                          "unknown group name in backreference" key))))))
      (($seq)
       (cons '$seq (map (lambda (n) (resolve-backrefs n names ngroups)) (cdr node))))
      (($alt)
       (cons '$alt (map (lambda (n) (resolve-backrefs n names ngroups)) (cdr node))))
      (($rep)
       (list '$rep (resolve-backrefs (cadr node) names ngroups)
             (caddr node) (cadddr node) (car (cddddr node))))
      (($group)
       (list '$group (resolve-backrefs (cadr node) names ngroups) (caddr node)))
      (($look)
       (list '$look (resolve-backrefs (cadr node) names ngroups) (caddr node)))
      (($lookbehind)
       (list '$lookbehind (resolve-backrefs (cadr node) names ngroups)
             (caddr node) (cadddr node)))
      (($atomic)
       (list '$atomic (resolve-backrefs (cadr node) names ngroups)))
      (($recurse)
       (let ((key (cadr node)))
         (if (integer? key)
             node
             (cond ((assq key names)
                    => (lambda (p) ($recurse (cdr p))))
                   (else (raise-regexp-parse-error
                          "unknown group name in recursion" key))))))
      (($condition)
       (let* ((test (cadr node))
              (resolved-test
               (case (car test)
                 ((group recurse)
                  (let ((key (cadr test)))
                    (if (integer? key)
                        test
                        (cond ((assq key names)
                               => (lambda (p) (list (car test) (cdr p))))
                              (else (raise-regexp-parse-error
                                     "unknown group name in condition" key))))))
                 ((assert)
                  (list 'assert
                        (resolve-backrefs (cadr test) names ngroups)
                        (caddr test)))
                 (else test))))
         (list '$condition resolved-test
               (resolve-backrefs (caddr node) names ngroups)
               (resolve-backrefs (cadddr node) names ngroups))))
      (($define)
       (list '$define (resolve-backrefs (cadr node) names ngroups)))
      (else node)))

  (define (catastrophe-free? node)
    (case (car node)
      (($epsilon $char $any $class $anchor $backref) #t)
      (($seq $alt) (for-all catastrophe-free? (cdr node)))
      (($group $look $lookbehind $atomic) (catastrophe-free? (cadr node)))
      (($rep)
       (let ((max (cadddr node)))
         (and (catastrophe-free? (cadr node))
              (or max (memq (caadr node) '($char $class))))))
      (else #f)))

  (define (fixed-literal node)
    (case (car node)
      (($char) (string (cadr node)))
      (($epsilon $anchor) "")
      (($group $atomic) (fixed-literal (cadr node)))
      (($seq)
       (let loop ((nodes (cdr node)) (parts '()))
         (if (null? nodes)
             (string-concatenate-reverse parts)
             (let ((part (fixed-literal (car nodes))))
               (and part (loop (cdr nodes) (cons part parts)))))))
      (else #f)))

  (define (longer-required a b)
    (cond ((not a) b)
          ((not b) a)
          ((>= (string-length a) (string-length b)) a)
          (else b)))

  (define (nonempty-string s)
    (and s (positive? (string-length s)) s))

  (define (required-sequence nodes)
    (let loop ((nodes nodes) (run "") (best #f))
      (if (null? nodes)
          (longer-required (nonempty-string run) best)
          (let ((literal (fixed-literal (car nodes))))
            (if literal
                (loop (cdr nodes) (string-append run literal) best)
                (loop (cdr nodes) ""
                      (longer-required
                       (required-string (car nodes))
                       (longer-required (nonempty-string run) best))))))))

  (define (literal-contained? text literal)
    (and (string-contains text literal) #t))

  (define (required-string node)
    (case (car node)
      (($char) (string (cadr node)))
      (($group $atomic) (required-string (cadr node)))
      (($seq) (required-sequence (cdr node)))
      (($rep)
       (and (> (caddr node) 0)
            (required-string (cadr node))))
      (($alt)
       (let ((candidates (map required-string (cdr node))))
         (and (pair? candidates)
              (for-all values candidates)
              (let ((candidate
                     (car (list-sort
                           (lambda (a b)
                             (< (string-length a) (string-length b)))
                           candidates))))
                (and candidate
                     (for-all (lambda (s) (literal-contained? s candidate))
                              candidates)
                     candidate)))))
      (else #f)))

  (define (leading-anchor ast)
    (let loop ((nodes (if (eq? (car ast) '$seq) (cdr ast) (list ast))))
      (cond ((null? nodes) #f)
            ((memq (caar nodes) '($epsilon $define))
             (loop (cdr nodes)))
            ((and (eq? (caar nodes) '$anchor)
                  (memq (cadar nodes) '(bol bos)))
             (cadar nodes))
            (else #f))))

  (define (literal-prefix ast)
    (let loop ((nodes (if (eq? (car ast) '$seq) (cdr ast) (list ast)))
               (acc '()))
      (cond ((null? nodes)
             (and (pair? acc) (list->string (reverse acc))))
            ((eq? (caar nodes) '$char)
             (loop (cdr nodes) (cons (cadar nodes) acc)))
            ((memq (caar nodes) '($epsilon $anchor $look $lookbehind))
             (loop (cdr nodes) acc))
            (else
             (and (pair? acc) (list->string (reverse acc)))))))

  (define (caseless-literal-prefix ast)
    (let loop ((nodes (if (eq? (car ast) '$seq) (cdr ast) (list ast)))
               (acc '()))
      (cond ((null? nodes)
             (and (pair? acc) (reverse acc)))
            ((and (eq? (caar nodes) '$class)
                  (pair? (cddar nodes))
                  (eq? (caddar nodes) 'literal-ci))
             (loop (cdr nodes) (cons (cadar nodes) acc)))
            ((memq (caar nodes) '($epsilon $anchor $look $lookbehind))
             (loop (cdr nodes) acc))
            (else
             (and (pair? acc) (reverse acc))))))

  (define (bol-at? text pos)
    (or (zero? pos)
        (char=? #\newline (string-ref text (- pos 1)))))

  (define (prefix-match? text pos prefix plen)
    (let loop ((i 1))
      (or (>= i plen)
          (and (char=? (string-ref text (+ pos i)) (string-ref prefix i))
               (loop (+ i 1))))))

  (define (make-bmh-table prefix)
    (let ((plen (string-length prefix)))
      (and (>= plen 4)
           (let ((table (make-vector 256 plen)))
             (let loop ((i 0))
               (when (< i (- plen 1))
                 (let ((ci (char->integer (string-ref prefix i))))
                   (when (< ci 256)
                     (vector-set! table ci (- plen 1 i))))
               (loop (+ i 1))))
             table))))

  (define (make-kmp-table prefix)
    (let* ((n (string-length prefix))
           (failure (make-vector n 0)))
      (let loop ((i 1) (j 0))
        (cond
          ((>= i n) failure)
          ((char=? (string-ref prefix i) (string-ref prefix j))
           (vector-set! failure i (+ j 1))
           (loop (+ i 1) (+ j 1)))
          ((positive? j)
           (loop i (vector-ref failure (- j 1))))
          (else
           (loop (+ i 1) 0))))))

  (define (search-prefix-kmp text start len prefix anchor failure try)
    (let ((plen (string-length prefix)))
      (let scan ((i start) (j 0))
        (cond
          ((>= i len) #f)
          ((and (positive? j)
                (not (char=? (string-ref text i) (string-ref prefix j))))
           (scan i (vector-ref failure (- j 1))))
          (else
           (let ((j (if (char=? (string-ref text i) (string-ref prefix j))
                        (+ j 1)
                        j)))
             (if (= j plen)
                 (let* ((q (+ i 1 (- plen)))
                        (r (and (or (not (eq? anchor 'bol)) (bol-at? text q))
                                (try q))))
                   (if r
                       r
                       (scan (+ i 1) (vector-ref failure (- plen 1)))))
                 (scan (+ i 1) j))))))))

  (define (ascii-charset? cs)
    (for-all (lambda (range) (< (char->integer (cdr range)) 256)) cs))

  (define (make-bmh-ci-table prefix)
    (let ((plen (length prefix)))
      (and (>= plen 4)
           (for-all ascii-charset? prefix)
           (let ((table (make-vector 256 plen)))
             (let loop ((i 0) (sets prefix))
               (when (< i (- plen 1))
                 (let ((cs (car sets)))
                   (do ((code 0 (+ code 1))) ((= code 256))
                     (when (charset-contains? cs (integer->char code))
                       (vector-set! table code (- plen 1 i)))))
               (loop (+ i 1) (cdr sets))))
             table))))

  (define (make-kmp-ci-table prefix)
    (let* ((sets (list->vector prefix))
           (n (vector-length sets))
           (failure (make-vector n 0)))
      (let loop ((i 1) (j 0))
        (cond
          ((>= i n) failure)
          ((equal? (vector-ref sets i) (vector-ref sets j))
           (vector-set! failure i (+ j 1))
           (loop (+ i 1) (+ j 1)))
          ((positive? j)
           (loop i (vector-ref failure (- j 1))))
          (else
           (loop (+ i 1) 0))))))

  (define (search-prefix-ci-kmp text start len prefix anchor failure try)
    (let ((plen (vector-length prefix)))
      (let scan ((i start) (j 0))
        (cond
          ((>= i len) #f)
          ((and (positive? j)
                (not (charset-contains? (vector-ref prefix j) (string-ref text i))))
           (scan i (vector-ref failure (- j 1))))
          (else
           (let ((j (if (charset-contains? (vector-ref prefix j) (string-ref text i))
                        (+ j 1)
                        j)))
             (if (= j plen)
                 (let* ((q (+ i 1 (- plen)))
                        (r (and (or (not (eq? anchor 'bol)) (bol-at? text q))
                                (try q))))
                   (if r
                       r
                       (scan (+ i 1) (vector-ref failure (- plen 1)))))
                 (scan (+ i 1) j))))))))

)
