;; -*- mode: scheme; coding: utf-8 -*-
;; SRE (S-expression regexp, SRFI-115 style) frontend for ufo-regexp.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp sre)
  (export sre->ast)          ; sre -> (values ast ngroups names)
  (import (rnrs (6))
          (only (srfi :1 lists) append-map)
          (ufo regexp ast)
          (ufo regexp parse))

;;; SRE -> AST.  Supported forms:
;;;   string, char                       literals
;;;   any                                any character (incl. newline)
;;;   numeric whitespace upper-case lower-case alpha alphabetic
;;;   alphanumeric word                  character classes
;;;   bol eol bos eos wb nwb             anchors
;;;   (: sre...)  (seq sre...)           sequence
;;;   (or sre...)                        alternation
;;;   (* sre...) (*? sre...)             0+ repetitions (greedy/lazy)
;;;   (+ sre...) (+? sre...)             1+ repetitions
;;;   (? sre...) (?? sre...)             0 or 1
;;;   (= n sre...)                       exactly n times
;;;   (>= n sre...)                      at least n times
;;;   (** m n sre...) (? ** m n sre...)  m..n times (n may be #f; lazy with ?)
;;;   (char c) (char-range a b) (char-set "abc")
;;;   (group name sre...)                named capturing group
;;;   (look sre...) (neg-look sre...)    lookahead / negative lookahead
;;;   (look-behind sre...) (neg-look-behind sre...)
;;;                                      fixed-width lookbehind assertions
;;;   (atomic sre...)                    atomic group (no internal backtracking)
;;;   (backref name-or-index)

(define (sre->ast sre)
  (let ((ngroups 1)
        (names '()))
    (define (fail msg . irritants)
      (apply raise-regexp-parse-error msg (cons sre irritants)))
    (define (new-group! name)
      (let ((idx ngroups))
        (set! ngroups (+ ngroups 1))
        (when name (set! names (cons (cons name idx) names)))
        idx))

    (define (compile sre)
      (cond
        ((string? sre)
         (if (zero? (string-length sre))
             ($epsilon)
             (cons '$seq (map $char (string->list sre)))))
        ((char? sre) ($char sre))
        ((symbol? sre) (compile-symbol sre))
        ((pair? sre) (compile-form sre))
        (else (fail "invalid SRE" sre))))

    (define (compile-symbol s)
      (case s
        ((any) ($class cs:any))
        ((numeric) ($class cs:digit))
        ((whitespace) ($class cs:space))
        ((upper-case) ($class cs:upper))
        ((lower-case) ($class cs:lower))
        ((alpha alphabetic) ($class cs:alpha))
        ((alphanumeric) ($class cs:alnum))
        ((word) ($class cs:word))
        ((bol) ($anchor 'bol))
        ((eol) ($anchor 'eol))
        ((bos) ($anchor 'bos))
        ((eos) ($anchor 'eos))
        ((wb) ($anchor 'wb))
        ((nwb) ($anchor 'nwb))
        (else (fail "unknown SRE symbol" s))))

    (define (compile-form form)
      (let ((head (car form))
            (args (cdr form)))
        ;; `+?` is not a valid R6RS identifier, so detect it via its name
        (if (and (symbol? head) (string=? (symbol->string head) "+?"))
            (begin
              (unless (= 1 (length args))
                (fail "quantifier takes exactly one argument" head))
              ($rep (compile (car args)) 1 #f #f))
            (case head
          ((seq :)
           (if (null? args) ($epsilon) (cons '$seq (map compile args))))
          ((or)
           (if (null? args) ($epsilon) (cons '$alt (map compile args))))
          ((* *? +)
           (unless (= 1 (length args))
             (fail "quantifier takes exactly one argument" head))
           (let ((m (compile (car args))))
             (case head
               ((* ) ($rep m 0 #f #t))
               ((*?) ($rep m 0 #f #f))
               ((+)  ($rep m 1 #f #t)))))
          ((? ??)
           (cond
             ;; (? ** m n sre...) — lazy bounded repetition
             ((and (pair? args) (eq? (car args) '**))
              (let ((m (cadr args)) (n (caddr args)) (rest (cdddr args)))
                (unless (and (integer? m) (>= m 0)
                             (or (eq? n #f) (and (integer? n) (>= n m))))
                  (fail "bad (? ** m n sre...) form" form))
                ($rep (compile (cons 'seq rest)) m n #f)))
             (else
              (unless (= 1 (length args))
                (fail "quantifier takes exactly one argument" head))
              (let ((m (compile (car args))))
                (if (eq? head '?)
                    ($rep m 0 1 #t)
                    ($rep m 0 1 #f))))))
          ((=)
           (unless (and (>= (length args) 2) (integer? (car args)) (>= (car args) 0))
             (fail "bad (= n sre...) form" form))
           ($rep (compile (cons 'seq (cdr args))) (car args) (car args) #t))
          ((>=)
           (unless (and (>= (length args) 2) (integer? (car args)) (>= (car args) 0))
             (fail "bad (>= n sre...) form" form))
           ($rep (compile (cons 'seq (cdr args))) (car args) #f #t))
          ((**)
           (unless (and (>= (length args) 3)
                        (integer? (car args)) (>= (car args) 0)
                        (or (eq? (cadr args) #f)
                            (and (integer? (cadr args)) (>= (cadr args) (car args)))))
             (fail "bad (** m n sre...) form" form))
           ($rep (compile (cons 'seq (cddr args))) (car args) (cadr args) #t))
          ((char)
           (unless (and (= 1 (length args)) (char? (car args)))
             (fail "bad (char c) form" form))
           ($char (car args)))
          ((char-range)
           (unless (and (= 2 (length args)) (char? (car args)) (char? (cadr args)))
             (fail "bad (char-range a b) form" form))
           ($class (charset-range (car args) (cadr args))))
          ((char-set)
           (unless (and (= 1 (length args)) (string? (car args)))
             (fail "bad (char-set \"...\") form" form))
           ($class (charset-normalize
                    (append-map charset-of-char
                                (string->list (car args))))))
          ((group)
           (unless (and (>= (length args) 2) (symbol? (car args)))
             (fail "bad (group name sre...) form" form))
           (let ((idx (new-group! (car args))))
             ($group (compile (cons 'seq (cdr args))) idx)))
          ((look)
           ($look (compile (cons 'seq args)) #t))
          ((neg-look)
           ($look (compile (cons 'seq args)) #f))
          ((look-behind)
           ($lookbehind (compile (cons 'seq args)) #t))
          ((neg-look-behind)
           ($lookbehind (compile (cons 'seq args)) #f))
          ((atomic)
           ($atomic (compile (cons 'seq args))))
          ((backref)
           (unless (= 1 (length args))
             (fail "bad (backref x) form" form))
           (unless (or (integer? (car args)) (symbol? (car args)))
             (fail "bad backreference key" (car args)))
           ($backref (car args)))
          (else (fail "unknown SRE form" head))))))

    (let ((ast (compile sre)))
      (values ast ngroups (reverse names)))))

)
