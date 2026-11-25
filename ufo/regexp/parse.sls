;; -*- mode: scheme; coding: utf-8 -*-
;; PCRE-like string pattern parser for ufo-regexp.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp parse)
  (export parse-string)      ; string -> (values ast ngroups names)
  (import (rnrs (6))
          (only (srfi :13 strings) string-index)
          (ufo regexp ast))

;;; Grammar (recursive descent):
;;;   alt   := seq ("|" seq)*
;;;   seq   := piece*
;;;   piece := atom quantifier?
;;;   atom  := "(" group | "[" class | "." | "^" | "$" | "\" escape | char
;;;   group := ")" | "?:" alt ")" | "?<name>" alt ")" | "?=" alt ")" | "?!" alt ")"
;;;   class := "^"? (item)* "]"     (first "]" is literal)

(define (parse-string s)
  (unless (string? s)
    (raise-regexp-parse-error "pattern must be a string" s))
  (let ((n (string-length s))
        (ngroups 1)                    ; group 0 = whole match
        (names '()))
    (define (fail msg . irritants)
      (apply raise-regexp-parse-error msg (cons s irritants)))
    (define (next i) (and (< i n) (string-ref s i)))

    ;; -- read a run of digits ------------------------------------------
    (define (read-number i)
      (let loop ((i i) (acc 0) (any? #f))
        (let ((c (next i)))
          (if (and c (char-numeric? c))
              (loop (+ i 1) (+ (* acc 10) (- (char->integer c) 48)) #t)
              (values acc i any?)))))

    ;; -- alternation ----------------------------------------------------
    (define (parse-alt i)
      (let loop ((i i) (acc '()))
        (let-values (((seq i2) (parse-seq i)))
          (let ((acc (cons seq acc)))
            (if (and (next i2) (char=? #\| (next i2)))
                (loop (+ i2 1) acc)
                (values (if (null? (cdr acc))
                            (car acc)
                            (cons '$alt (reverse acc)))
                        i2))))))

    (define (parse-seq i)
      (let loop ((i i) (acc '()))
        (let ((c (next i)))
          (if (or (not c) (char=? c #\|) (char=? c #\)))
              (values (cond ((null? acc) ($epsilon))
                            ((null? (cdr acc)) (car acc))
                            (else (cons '$seq (reverse acc))))
                      i)
              (let-values (((piece i2) (parse-piece i)))
                (loop i2 (cons piece acc)))))))

    ;; -- piece = atom + quantifier --------------------------------------
    (define (parse-piece i)
      (let-values (((atom i2) (parse-atom i)))
        (parse-quant atom i2)))

    (define (parse-quant atom i)
      (let ((c (next i)))
        (cond
          ((not c) (values atom i))
          ((char=? c #\*)
           (wrap-quantifier ($rep atom 0 #f #t) (+ i 1)))
          ((char=? c #\+)
           (wrap-quantifier ($rep atom 1 #f #t) (+ i 1)))
          ((char=? c #\?)
           (wrap-quantifier ($rep atom 0 1 #t) (+ i 1)))
          ((char=? c #\{)
           (let-values (((res i2) (parse-braces atom i)))
             (if res
                 (wrap-quantifier res i2)
                 ;; not a valid {m,n}: `{` is a literal character
                 (values atom i))))
          (else (values atom i)))))

    ;; after a quantifier, `?` makes it lazy and `+` makes it possessive
    (define (wrap-quantifier rep i)
      (cond ((and (next i) (char=? #\? (next i)))
             (values ($rep (cadr rep) (caddr rep) (cadddr rep) #f) (+ i 1)))
            ((and (next i) (char=? #\+ (next i)))
             (values ($atomic rep) (+ i 1)))
            (else (values rep i))))

    ;; parse {m} {m,} {m,n} starting at i (which points at `{`);
    ;; returns (values rep-or-#f index-after)
    (define (parse-braces atom i)
      (let-values (((m i1 any1) (read-number (+ i 1))))
        (cond
          ((not any1) (values #f i))
          ((and (next i1) (char=? #\} (next i1)))
           (values ($rep atom m m #t) (+ i1 1)))
          ((and (next i1) (char=? #\, (next i1)))
           (let-values (((m2 i2 any2) (read-number (+ i1 1))))
             (cond
               ((and (next i2) (char=? #\} (next i2)))
                (if any2
                    (if (< m2 m)
                        (fail "invalid repetition range: max < min" m m2)
                        (values ($rep atom m m2 #t) (+ i2 1)))
                    (values ($rep atom m #f #t) (+ i2 1))))
               (else (values #f i)))))
          (else (values #f i)))))

    ;; -- atoms ----------------------------------------------------------
    (define (parse-atom i)
      (let ((c (next i)))
        (cond
          ((not c) (fail "unexpected end of pattern"))
          ((char=? c #\() (parse-group (+ i 1)))
          ((char=? c #\[) (parse-class (+ i 1)))
          ((char=? c #\.) (values ($any) (+ i 1)))
          ((char=? c #\^) (values ($anchor 'bol) (+ i 1)))
          ((char=? c #\$) (values ($anchor 'eol) (+ i 1)))
          ((char=? c #\\) (parse-escape (+ i 1)))
          (else (values ($char c) (+ i 1))))))

    (define (parse-group i)
      (cond
        ((not (next i)) (fail "unterminated group"))
        ((char=? #\) (next i))
         ;; empty group
         (let ((idx ngroups))
           (set! ngroups (+ ngroups 1))
           (values ($group ($epsilon) idx) (+ i 1))))
        ((and (next i) (char=? #\? (next i)))
         (let ((c (next (+ i 1))))
           (cond
             ((char=? c #\:)
              ;; non-capturing group
              (let-values (((alt i2) (parse-alt (+ i 2))))
                (expect-rparen i2)
                (values alt (+ i2 1))))
             ((char=? c #\>)
              (let-values (((alt i2) (parse-alt (+ i 2))))
                (expect-rparen i2)
                (values ($atomic alt) (+ i2 1))))
             ((char=? c #\=)
              (let-values (((alt i2) (parse-alt (+ i 2))))
                (expect-rparen i2)
                (values ($look alt #t) (+ i2 1))))
             ((char=? c #\!)
              (let-values (((alt i2) (parse-alt (+ i 2))))
                (expect-rparen i2)
                (values ($look alt #f) (+ i2 1))))
             ((char=? c #\<)
              ;; named group (?<name> ...); i+1 points at `<`
              (let-values (((name i2) (read-name (+ i 1))))
                (parse-capturing-group i2 name)))
             (else (fail "unsupported group syntax" (next (+ i 1)))))))
        (else
         (parse-capturing-group i #f))))

    ;; read a group name terminated by `>`; i points at `<`
    (define (read-name i)
      (let ((j (string-index s #\> (+ i 1))))
        (if j
            (values (string->symbol (substring s (+ i 1) j)) (+ j 1))
            (fail "unterminated group name"))))

    (define (expect-rparen i)
      (unless (and (next i) (char=? #\) (next i)))
        (fail "expected )")))

    ;; parse "alt )" and wrap it in a capturing group.  The group index
    ;; is allocated BEFORE the body is parsed so that numbering follows
    ;; the position of the opening parenthesis.
    (define (parse-capturing-group i name)
      (let ((idx ngroups))
        (set! ngroups (+ ngroups 1))
        (when name
          (set! names (cons (cons name idx) names)))
        (let-values (((alt i2) (parse-alt i)))
          (expect-rparen i2)
          (values ($group alt idx) (+ i2 1)))))

    ;; -- character classes ----------------------------------------------
    (define (parse-class i)
      (let ((negate (and (next i) (char=? #\^ (next i)))))
        (let loop ((i (if negate (+ i 1) i))
                   (first? #t)
                   (ranges '()))
          (let ((c (next i)))
            (cond
              ((not c) (fail "unterminated character class"))
              ((and (char=? c #\]) (not first?))
               (let ((cs (charset-normalize ranges)))
                 (values ($class (if negate (charset-complement cs) cs))
                         (+ i 1))))
              ((char=? c #\\)
               (let-values (((set i2) (parse-class-escape (+ i 1))))
                 (loop i2 #f (append set ranges))))
              (else
               ;; possible range c-d
               (let ((c1 c) (i1 (+ i 1)))
                 (if (and (next i1)
                          (char=? #\- (next i1))
                          (next (+ i1 1))
                          (not (char=? #\] (next (+ i1 1)))))
                     (let ((c2 (next (+ i1 1))))
                       (loop (+ i1 2) #f
                             (cons (cons (min-char c1 c2) (max-char c1 c2))
                                   ranges)))
                     (loop i1 #f (cons (cons c1 c1) ranges))))))))))

    (define (min-char a b) (if (char<=? a b) a b))
    (define (max-char a b) (if (char<=? a b) b a))

    ;; escapes inside classes; returns (values list-of-ranges next-index)
    (define (parse-class-escape i)
      (let ((c (next i)))
        (cond
          ((not c) (fail "trailing backslash in class"))
          ((char=? c #\b) (values (list (cons (integer->char 8) (integer->char 8))) (+ i 1)))
          (else
           (let-values (((kind val i2) (parse-escape-common i)))
             (case kind
               ((char) (values (list (cons val val)) i2))
               ((set) (values val i2))
               (else (fail "invalid escape in class" c))))))))

    ;; -- escapes ---------------------------------------------------------
    (define (parse-escape i)
      (let-values (((kind val i2) (parse-escape-common i)))
        (case kind
          ((char) (values ($char val) i2))
          ((set) (values ($class val) i2))
          ((anchor) (values ($anchor val) i2))
          ((backref) (values ($backref val) i2))
          (else (fail "invalid escape" (next i))))))

    ;; shared escape handling.
    ;; returns (values kind value next-index) where kind is
    ;;   char    - value is a char
    ;;   set     - value is a charset (list of ranges)
    ;;   anchor  - value is an anchor kind symbol
    ;;   backref - value is an integer index or a symbol name
    (define (parse-escape-common i)
      (let ((c (next i)))
        (cond
          ((not c) (fail "trailing backslash at end of pattern"))
          ((char-numeric? c)
           (if (char=? c #\0)
               (values 'char (integer->char 0) (+ i 1))
               (let-values (((num i2 any) (read-number i)))
                 (values 'backref num i2))))
          ((char=? c #\x)
           (values 'char (hex-char (+ i 1) 2) (+ i 1 2)))
          ((char=? c #\u)
           (values 'char (hex-char (+ i 1) 4) (+ i 1 4)))
          ((char=? c #\k)
           (unless (and (next (+ i 1)) (char=? #\< (next (+ i 1))))
             (fail "expected < after \\k"))
           (let-values (((name i2) (read-name (+ i 1))))
             (values 'backref name i2)))
          (else
           (let ((i2 (+ i 1)))
             (case c
               ((#\d) (values 'set cs:digit i2))
               ((#\D) (values 'set (charset-complement cs:digit) i2))
               ((#\w) (values 'set cs:word i2))
               ((#\W) (values 'set (charset-complement cs:word) i2))
               ((#\s) (values 'set cs:space i2))
               ((#\S) (values 'set (charset-complement cs:space) i2))
               ((#\n) (values 'char #\newline i2))
               ((#\r) (values 'char #\return i2))
               ((#\t) (values 'char #\tab i2))
               ((#\f) (values 'char (integer->char 12) i2))
               ((#\v) (values 'char (integer->char 11) i2))
               ((#\a) (values 'char (integer->char 7) i2))
               ((#\e) (values 'char (integer->char 27) i2))
               ((#\b) (values 'anchor 'wb i2))
               ((#\B) (values 'anchor 'nwb i2))
               ((#\A) (values 'anchor 'bos i2))
               ((#\z #\Z) (values 'anchor 'eos i2))
               (else (values 'char c i2))))))))

    (define (hex-char i count)
      (let loop ((j 0) (acc 0))
        (if (= j count)
            (integer->char acc)
            (let ((c (next (+ i j))))
              (cond
                ((not c) (fail "bad hex escape"))
                ((and (char>=? c #\0) (char<=? c #\9))
                 (loop (+ j 1) (+ (* acc 16) (- (char->integer c) 48))))
                ((and (char>=? c #\a) (char<=? c #\f))
                 (loop (+ j 1) (+ (* acc 16) (- (char->integer c) 87))))
                ((and (char>=? c #\A) (char<=? c #\F))
                 (loop (+ j 1) (+ (* acc 16) (- (char->integer c) 55))))
                (else (fail "bad hex escape" c)))))))

    ;; -- validation -------------------------------------------------------
    (define (validate-backrefs ast ngroups)
      (let loop ((node ast))
        (case (car node)
          (($backref)
           (let ((key (cadr node)))
             (when (and (integer? key)
                        (or (< key 1) (>= key ngroups)))
               (raise-regexp-parse-error
                "backreference refers to a non-existent group" key))))
          (($seq $alt)
           (for-each loop (cdr node)))
          (($rep) (loop (cadr node)))
          (($group) (loop (cadr node)))
          (($look) (loop (cadr node)))
          (($atomic) (loop (cadr node)))
          (else #t))))

    ;; -- top level -------------------------------------------------------
    (let-values (((ast i) (parse-alt 0)))
      (unless (>= i n)
        (fail "unexpected )" i))
      ;; validate numeric backreferences against the group count
      (validate-backrefs ast ngroups)
      (values ast ngroups (reverse names)))))

)
