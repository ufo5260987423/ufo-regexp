;; -*- mode: scheme; coding: utf-8 -*-
;; AST and charset representation for ufo-regexp.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp ast)
  (export
    ;; conditions
    &regexp-error &regexp-parse-error &regexp-backtrack-limit
    make-regexp-error make-regexp-parse-error make-regexp-backtrack-limit
    regexp-error? regexp-parse-error? regexp-backtrack-limit?
    raise-regexp-parse-error
    ;; AST nodes
    $epsilon $char $any $class $anchor $seq $alt $rep $group $backref $look $lookbehind $atomic
    $condition $recurse $define $verb
    make-$char make-$any make-$class make-$anchor make-$seq make-$alt
    make-$rep make-$group make-$backref make-$look make-$lookbehind make-$atomic
    make-$condition make-$recurse make-$define make-$verb
    ast-fixed-length
    ;; charsets: a charset is a sorted list of disjoint (lo . hi) char ranges
    charset charset? charset-of-char charset-range charset-union*
    charset-complement charset-contains? charset-normalize charset-case-fold charset->predicate
    word-char?
    ;; predefined charsets
    cs:dot cs:digit cs:word cs:space cs:upper cs:lower cs:alpha cs:alnum
    cs:ascii cs:any)
  (import (rnrs (6)) (rnrs unicode (6)) (only (srfi :1 lists) append-map))

;;; ------------------------------------------------------------------
;;; Conditions
;;; ------------------------------------------------------------------

(define-condition-type &regexp-error &error
  make-regexp-error regexp-error?)

(define-condition-type &regexp-parse-error &regexp-error
  make-regexp-parse-error regexp-parse-error?)

(define-condition-type &regexp-backtrack-limit &regexp-error
  make-regexp-backtrack-limit regexp-backtrack-limit?)

(define (raise-regexp-parse-error message . irritants)
  (raise (condition (make-who-condition 'regexp)
                    (make-message-condition message)
                    (make-irritants-condition irritants)
                    (make-regexp-parse-error))))

;;; ------------------------------------------------------------------
;;; AST nodes (tagged lists)
;;; ------------------------------------------------------------------

(define ($epsilon) '($epsilon))
(define ($char c) (list '$char c))
(define ($any) '($any))
(define ($class cs) (list '$class cs))
(define ($anchor kind) (list '$anchor kind))
(define ($seq . nodes) (if (and (= 1 (length nodes)) (pair? (car nodes)))
                           (error 'make-$seq "bad args" nodes)
                           (cons '$seq nodes)))
(define ($alt . nodes) (cons '$alt nodes))
(define ($rep node min max greedy) (list '$rep node min max greedy))
(define ($group node index) (list '$group node index))
(define ($backref key) (list '$backref key))
(define ($look node positive) (list '$look node positive))
(define ($lookbehind node positive)
  (let ((width (ast-fixed-length node)))
    (unless width
      (raise-regexp-parse-error "lookbehind requires a fixed-length body"))
    (list '$lookbehind node positive width)))
(define ($atomic node) (list '$atomic node))
(define ($condition test yes no) (list '$condition test yes no))
(define ($recurse key) (list '$recurse key))
(define ($define node) (list '$define node))
(define ($verb kind) (list '$verb kind))

(define make-$char $char)
(define make-$any $any)
(define make-$class $class)
(define make-$anchor $anchor)
(define make-$seq (lambda nodes (cons '$seq nodes)))
(define make-$alt (lambda nodes (cons '$alt nodes)))
(define make-$rep $rep)
(define make-$group $group)
(define make-$backref $backref)
(define make-$look $look)
(define make-$lookbehind $lookbehind)
(define make-$atomic $atomic)
(define make-$condition $condition)
(define make-$recurse $recurse)
(define make-$define $define)
(define make-$verb $verb)

(define (ast-fixed-length node)
  (case (car node)
    (($epsilon $anchor $look $lookbehind) 0)
    (($char $any $class) 1)
    (($seq)
     (let loop ((nodes (cdr node)) (width 0))
       (if (null? nodes)
           width
           (let ((n (ast-fixed-length (car nodes))))
             (and n (loop (cdr nodes) (+ width n)))))))
    (($alt)
     (if (null? (cdr node))
         0
         (let ((width (ast-fixed-length (cadr node))))
           (and width
                (let loop ((nodes (cddr node)))
                  (cond ((null? nodes) width)
                        (else
                         (let ((n (ast-fixed-length (car nodes))))
                           (and n (= n width) (loop (cdr nodes)))))))))))
    (($rep)
     (and (integer? (cadddr node))
          (= (caddr node) (cadddr node))
          (let ((n (ast-fixed-length (cadr node))))
            (and n (* n (caddr node))))))
    (($group $atomic) (ast-fixed-length (cadr node)))
    (($define $verb) 0)
    (($condition)
     (let ((yes (ast-fixed-length (caddr node)))
           (no (ast-fixed-length (cadddr node))))
       (and yes no (= yes no) yes)))
    (else #f)))

;;; ------------------------------------------------------------------
;;; Charsets
;;; ------------------------------------------------------------------

(define (charset? x)
  (and (list? x)
       (for-all (lambda (r)
                  (and (pair? r)
                       (char? (car r)) (char? (cdr r))
                       (char<=? (car r) (cdr r))))
                x)))

(define (charset . ranges)
  (charset-normalize ranges))

(define (charset-of-char c) (list (cons c c)))

(define (charset-range a b)
  (if (char<=? a b)
      (list (cons a b))
      (list (cons b a))))

(define (charset-normalize ranges)
  ;; sort by lo, merge overlapping/adjacent ranges
  (let ((sorted (list-sort (lambda (r1 r2) (char<? (car r1) (car r2))) ranges)))
    (let loop ((in sorted) (out '()))
      (cond ((null? in) (reverse out))
            ((null? out) (loop (cdr in) (list (car in))))
            (else
             (let* ((top (car out))
                    (r (car in))
                    ;; extend top's hi if r starts at or before top's hi+1
                    (top-hi+1 (+ 1 (char->integer (cdr top)))))
               (if (<= (char->integer (car r)) top-hi+1)
                   (loop (cdr in)
                         (cons (cons (car top)
                                     (if (char>? (cdr r) (cdr top))
                                         (cdr r)
                                         (cdr top)))
                               (cdr out)))
                   (loop (cdr in) (cons r out)))))))))

(define case-fold-groups #f)

(define (all-case-fold-groups)
  (unless case-fold-groups
    (let ((table (make-eqv-hashtable)))
      (let loop ((code 0))
        (when (<= code #x10FFFF)
          (unless (<= #xD800 code #xDFFF)
            (let* ((c (integer->char code))
                   (folded (char-foldcase c)))
              (unless (char=? c folded)
                (hashtable-update! table folded
                                   (lambda (chars) (cons c chars))
                                   (list folded)))))
          (loop (+ code 1))))
      (let ((keys (hashtable-keys table)))
        (set! case-fold-groups
              (let loop ((i 0) (groups '()))
                (if (= i (vector-length keys))
                    groups
                    (let ((key (vector-ref keys i)))
                      (loop (+ i 1)
                            (cons (cons key (hashtable-ref table key '()))
                                  groups)))))))))
  case-fold-groups)

(define (charset-case-fold cs)
  (let ((members
         (let loop ((groups (all-case-fold-groups)) (extra '()))
           (if (null? groups)
               extra
               (let ((chars (car groups)))
                 (if (exists (lambda (c) (charset-contains? cs c)) chars)
                     (loop (cdr groups)
                           (append (append-map charset-of-char chars) extra))
                     (loop (cdr groups) extra)))))))
    (charset-normalize (append cs members))))

(define (charset-union* sets)
  (charset-normalize (apply append sets)))

(define (charset-complement cs)
  ;; complement within the full Unicode scalar range
  (let loop ((cs cs) (next 0) (out '()))
    (cond ((null? cs)
           (if (<= next #x10FFFF)
               (reverse (cons (cons (integer->char next)
                                    (integer->char #x10FFFF)) out))
               (reverse out)))
          (else
           (let* ((lo (char->integer (caar cs)))
                  (hi (char->integer (cdar cs)))
                  (out (if (< next lo)
                           (cons (cons (integer->char next)
                                       (integer->char (- lo 1))) out)
                           out)))
             (loop (cdr cs) (+ hi 1) out))))))

(define (charset-contains? cs c)
  (let ((ci (char->integer c)))
    (let loop ((cs cs))
      (cond ((null? cs) #f)
            ((< ci (char->integer (caar cs))) #f)
            ((<= ci (char->integer (cdar cs))) #t)
            (else (loop (cdr cs)))))))

(define (charset->predicate cs)
  (lambda (c) (charset-contains? cs c)))

;;; ------------------------------------------------------------------
;;; Predefined charsets (ASCII semantics, as in PCRE without Unicode)
;;; ------------------------------------------------------------------

(define cs:dot    (charset-range (integer->char 0) (integer->char #x10FFFF)))
(define cs:digit  '((#\0 . #\9)))
(define cs:upper  '((#\A . #\Z)))
(define cs:lower  '((#\a . #\z)))
(define cs:alpha  (charset-union* (list cs:upper cs:lower)))
(define cs:alnum  (charset-union* (list cs:alpha cs:digit)))
(define cs:word   (charset-union* (list cs:alnum (charset-of-char #\_))))
(define cs:space  (charset-normalize
                   (append-map charset-of-char
                               '(#\space #\tab #\newline #\return #\x0B #\x0C))))
(define cs:ascii  (charset-range (integer->char 0) (integer->char #x7F)))
(define cs:any    (charset-range (integer->char 0) (integer->char #x10FFFF)))

(define (word-char? c)
  (charset-contains? cs:word c))

)
