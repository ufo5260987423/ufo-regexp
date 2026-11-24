;; -*- mode: scheme; coding: utf-8 -*-
;; Backtracking matching engine for ufo-regexp.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp engine)
  (export
    ;; parameters
    regexp-backtrack-limit regexp-backtrack-counter regexp-use-nfa
    ;; regexp and match record types
    regexp-obj regexp-obj? make-regexp-obj
    regexp-obj-source regexp-obj-ngroups regexp-obj-names regexp-obj-matcher
    match-obj match-obj? make-match-obj
    match-obj-text match-obj-start match-obj-end
    match-obj-groups match-obj-names
    ;; compilation and search
    compile-ast            ; ast ngroups names -> matcher, prefix, required string
    make-searcher          ; matcher ngroups -> (text start) -> (cons end groups) | #f
    resolve-group-index    ; names group -> index or #f
    resolve-backrefs
    literal-prefix
    leading-anchor
    catastrophe-free?
    required-char
    required-string
    make-bmh-table
    make-kmp-table
    search-prefix-kmp
    )
  (import (rnrs (6)) (only (chezscheme) make-parameter)
          (ufo regexp ast) (ufo regexp nfa))

;;; ------------------------------------------------------------------
;;; Parameters
;;; ------------------------------------------------------------------

;; Maximum number of "steps" (primitive character checks) before the
;; engine raises a &regexp-backtrack-limit condition.  #f = unlimited.
(define regexp-backtrack-limit (make-parameter 10000000))

(define regexp-backtrack-counter (make-parameter 0))

(define regexp-use-nfa (make-parameter #f))

;;; ------------------------------------------------------------------
;;; Records
;;; ------------------------------------------------------------------

(define-record-type regexp-obj
  (fields source           ; original pattern (string or SRE)
          ngroups          ; number of groups incl. group 0
          names            ; alist: symbol -> group index
          matcher))        ; searcher closure: (text start) -> (cons end groups) | #f

(define-record-type match-obj
  (fields text start end groups names))

(define (resolve-group-index names group)
  (cond ((integer? group)
         (and (>= group 0) group))
        ((symbol? group)
         (cond ((assq group names) => cdr)
               (else #f)))
        (else #f)))

;;; ------------------------------------------------------------------
;;; Engine core
;;;
;;; A matcher is a procedure of five arguments:
;;;   (text pos groups succ fk) -> result
;;; where
;;;   succ : (pos2 groups2 fk2) -> result   (success continuation)
;;;   fk   : () -> result                    (failure continuation)
;;; `groups` is a vector threaded through the success continuations;
;;; captures copy the vector before setting, so backtracking paths
;;; always see a consistent state.  The final success continuation
;;; returns (cons end groups).
;;; ------------------------------------------------------------------

(define (tick!)
  (let ((n (+ 1 (regexp-backtrack-counter))))
    (regexp-backtrack-counter n)
    (let ((lim (regexp-backtrack-limit)))
      (when (and lim (>= n lim))
        (raise (condition (make-who-condition 'regexp)
                          (make-message-condition
                           "backtrack limit exceeded (catastrophic backtracking?)")
                          (make-regexp-backtrack-limit)))))))

(define (counted m)
  (lambda (text pos groups succ fk)
    (tick!)
    (m text pos groups succ fk)))

(define (string-match=? text start1 start2 len)
  (let loop ((i 0))
    (cond ((= i len) #t)
          ((char=? (string-ref text (+ start1 i))
                   (string-ref text (+ start2 i)))
           (loop (+ i 1)))
          (else #f))))

;;; ------------------------------------------------------------------
;;; Compilation
;;; ------------------------------------------------------------------

;; Resolve backreferences and reject unknown names or invalid group indices.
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
                  => (lambda (p) (make-$backref (cdr p))))
                 (else (raise-regexp-parse-error
                        "unknown group name in backreference" key))))))
    (($seq) (cons '$seq (map (lambda (n) (resolve-backrefs n names ngroups)) (cdr node))))
    (($alt) (cons '$alt (map (lambda (n) (resolve-backrefs n names ngroups)) (cdr node))))
    (($rep) (list '$rep (resolve-backrefs (cadr node) names ngroups)
                    (caddr node) (cadddr node) (car (cddddr node))))
    (($group) (list '$group (resolve-backrefs (cadr node) names ngroups) (caddr node)))
    (($look) (list '$look (resolve-backrefs (cadr node) names ngroups) (caddr node)))
    (else node)))

;; Compile an AST to a top-level matcher, a literal prefix for candidate
;; skipping, and an optional required string for the failure precheck.
(define (compile-ast ast ngroups names)
  (let ((ast (resolve-backrefs ast names ngroups)))
    (values (if (and (regexp-use-nfa) (nfa-safe? ast))
                (compile-nfa ast)
                (compile-node ast))
            (literal-prefix ast)
            (and (not (catastrophe-free? ast))
                 (required-string ast)))))

;; Conservative check: unbounded repetitions only scan a single char/class,
;; or are bounded, so no nested unbounded backtracking is possible.
(define (catastrophe-free? node)
  (case (car node)
    (($epsilon $char $any $class $anchor $backref) #t)
    (($seq $alt) (for-all catastrophe-free? (cdr node)))
    (($group $look) (catastrophe-free? (cadr node)))
    (($rep)
     (let ((max (cadddr node)))
       (and (catastrophe-free? (cadr node))
            (or max
                (memq (caadr node) '($char $class))))))
    (else #f)))

(define (fixed-literal node)
  (case (car node)
    (($char) (string (cadr node)))
    (($epsilon $anchor) "")
    (($group) (fixed-literal (cadr node)))
    (($seq)
     (let loop ((nodes (cdr node)) (parts '()))
       (if (null? nodes)
           (apply string-append (reverse parts))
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
  (let ((len (string-length text))
        (n (string-length literal)))
    (let scan ((pos 0))
      (and (<= (+ pos n) len)
           (or (let loop ((i 0))
                 (or (= i n)
                     (and (char=? (string-ref text (+ pos i))
                                  (string-ref literal i))
                          (loop (+ i 1)))))
               (scan (+ pos 1)))))))

(define (required-string node)
  (case (car node)
    (($char) (string (cadr node)))
    (($group) (required-string (cadr node)))
    (($seq) (required-sequence (cdr node)))
    (($rep)
     (and (> (caddr node) 0)
          (required-string (cadr node))))
    (($alt)
     (let ((candidates (map required-string (cdr node))))
       (and (pair? candidates)
            (for-all values candidates)
            (let ((candidate (car (list-sort
                                   (lambda (a b)
                                     (< (string-length a) (string-length b)))
                                   candidates))))
              (and candidate
                   (for-all (lambda (s) (literal-contained? s candidate))
                            candidates)
                   candidate)))))
    (else #f)))

(define (required-char node)
  (let ((required (required-string node)))
    (and required (string-ref required (- (string-length required) 1)))))

(define (nfa-safe? node)
  (case (car node)
    (($epsilon $char $any $class $anchor) #t)
    (($seq $alt)
     (and (pair? (cdr node)) (for-all nfa-safe? (cdr node))))
    (($rep) (nfa-safe? (cadr node)))
    (else #f)))

(define (leading-anchor ast)
  (let ((node (if (and (eq? (car ast) '$seq) (pair? (cdr ast)))
                  (cadr ast)
                  ast)))
    (and (eq? (car node) '$anchor)
         (memq (cadr node) '(bol bos))
         (cadr node))))

;; Extract a required literal prefix (the run of $char nodes at the
;; start of the pattern, ignoring leading zero-width assertions).
;; Returns a string or #f.
(define (literal-prefix ast)
  (let loop ((nodes (if (eq? (car ast) '$seq) (cdr ast) (list ast)))
             (acc '()))
    (cond ((null? nodes)
           (and (pair? acc) (list->string (reverse acc))))
          ((eq? (caar nodes) '$char)
           (loop (cdr nodes) (cons (cadar nodes) acc)))
          ((memq (caar nodes) '($anchor $look)) ; zero-width: transparent
           (loop (cdr nodes) acc))
          (else
           (and (pair? acc) (list->string (reverse acc)))))))

(define (compile-node node)
  (case (car node)
    (($epsilon)
     (lambda (text pos groups succ fk) (succ pos groups fk)))
    (($char)
     (let ((c (cadr node)))
       (counted
        (lambda (text pos groups succ fk)
          (if (and (< pos (string-length text))
                   (char=? c (string-ref text pos)))
              (succ (+ pos 1) groups fk)
              (fk))))))
    (($any)
     ;; `.` matches any character except #\newline
     (counted
      (lambda (text pos groups succ fk)
        (if (and (< pos (string-length text))
                 (not (char=? #\newline (string-ref text pos))))
            (succ (+ pos 1) groups fk)
            (fk)))))
    (($class)
     (let ((cs (cadr node)))
       (counted
        (lambda (text pos groups succ fk)
          (if (and (< pos (string-length text))
                   (charset-contains? cs (string-ref text pos)))
              (succ (+ pos 1) groups fk)
              (fk))))))
    (($anchor)
     (let ((pred (anchor-predicate (cadr node))))
       (counted
        (lambda (text pos groups succ fk)
          (if (pred text pos)
              (succ pos groups fk)
              (fk))))))
    (($seq)
     (compile-seq (cdr node)))
    (($alt)
     (compile-alt (cdr node)))
    (($rep)
     (compile-rep (compile-node (cadr node))
                  (caddr node) (cadddr node) (car (cddddr node))))
    (($group)
     (let ((m (compile-node (cadr node)))
           (idx (caddr node)))
       (lambda (text pos groups succ fk)
         (m text pos groups
            (lambda (pos2 groups2 fk2)
              ;; mutate in place; the paired failure continuation
              ;; restores the old value when this path is abandoned
              (let ((old (vector-ref groups2 idx)))
                (vector-set! groups2 idx (cons pos pos2))
                (succ pos2 groups2
                      (lambda ()
                        (vector-set! groups2 idx old)
                        (fk2)))))
            fk))))
    (($backref)
     (let ((idx (cadr node)))
       (counted
        (lambda (text pos groups succ fk)
          (let ((g (and (< idx (vector-length groups))
                        (vector-ref groups idx))))
            (if g
                (let ((len (- (cdr g) (car g))))
                  (if (and (<= (+ pos len) (string-length text))
                           (string-match=? text (car g) pos len))
                      (succ (+ pos len) groups fk)
                      (fk)))
                ;; unset group matches the empty string
                (succ pos groups fk)))))))
    (($look)
     (let ((m (compile-node (cadr node)))
           (positive? (caddr node)))
       (lambda (text pos groups succ fk)
         (m text pos groups
            ;; zero-width: do not consume input.  On success of a
            ;; positive lookahead, keep inner captures and allow
            ;; backtracking to re-enter the lookahead (fk2).
            (lambda (pos2 groups2 fk2)
              (if positive?
                  (succ pos groups2 fk2)
                  (fk)))
            (lambda ()
              (if positive?
                  (fk)
                  (succ pos groups fk)))))))
    (else
     (assertion-violation 'compile-node "unknown AST node" node))))

(define (rep-scannable? node)
  (and (eq? (car node) '$rep)
       (memq (caadr node) '($char $class))))

(define (take-literal nodes)
  (let loop ((nodes nodes) (chars '()))
    (if (and (pair? nodes) (eq? (caar nodes) '$char))
        (loop (cdr nodes) (cons (cadar nodes) chars))
        (values (list->string (reverse chars)) nodes))))

(define (literal-match? text pos literal)
  (let ((len (string-length text))
        (n (string-length literal)))
    (let loop ((i 0))
      (if (= i n)
          #t
          (begin
            (tick!)
            (and (< (+ pos i) len)
                 (char=? (string-ref text (+ pos i))
                         (string-ref literal i))
                 (loop (+ i 1))))))))

(define (compile-rep-then-literal rep literal rest . maybe-finish)
  (let* ((sub (cadr rep))
         (min (caddr rep))
         (max (cadddr rep))
         (greedy (car (cddddr rep)))
         (n (string-length literal))
         (tc (string-ref literal 0))
         (cs (if (eq? (car sub) '$char)
                 (charset-of-char (cadr sub))
                 (cadr sub)))
         (possessive? (and greedy (not (charset-contains? cs tc))))
         (finish (and (pair? maybe-finish) (car maybe-finish))))
    (define (scan-end text pos)
      (let ((limit (and max (+ pos max))))
        (let scan ((j pos))
          (if (and (< j (string-length text))
                   (or (not limit) (< j limit))
                   (charset-contains? cs (string-ref text j)))
              (begin (tick!) (scan (+ j 1)))
              j))))
    (define (continue text start q groups succ fk)
      (cond (finish (finish text start q groups succ fk))
            (rest (rest text (+ q n) groups succ fk))
            (else (succ (+ q n) groups fk))))
    (cond
      (possessive?
       (lambda (text pos groups succ fk)
         (let* ((pend (scan-end text pos))
                (q (if (and max (< (+ pos max) pend)) (+ pos max) pend)))
           (cond ((< q (+ pos min)) (fk))
                 ((literal-match? text q literal)
                  (continue text pos q groups succ fk))
                 (else (fk))))))
      (greedy
       (lambda (text pos groups succ fk)
         (let ((pend (scan-end text pos)))
           (let loop ((q (if (and max (< (+ pos max) pend)) (+ pos max) pend)))
             (cond ((< q (+ pos min)) (fk))
                   ((literal-match? text q literal)
                    (continue text pos q groups succ
                              (lambda () (loop (- q 1)))))
                   (else (loop (- q 1))))))))
      (else
       (lambda (text pos groups succ fk)
         (let ((pend (scan-end text pos)))
           (let loop ((q (+ pos min)))
             (cond ((or (> q pend)
                        (and max (> q (+ pos max))))
                    (fk))
                   ((literal-match? text q literal)
                    (continue text pos q groups succ
                              (lambda () (loop (+ q 1)))))
                   (else (loop (+ q 1)))))))))))

(define (group-rep-scannable? node)
  (and (eq? (car node) '$group)
       (let ((body (cadr node)))
         (and (eq? (car body) '$rep)
              (memq (caadr body) '($char $class))))))

(define (compile-group-rep-then-literal group literal rest-nodes)
  (let* ((rep (cadr group))
         (idx (caddr group))
         (n (string-length literal))
         (rest (and (pair? rest-nodes) (compile-seq rest-nodes)))
         (finish
          (lambda (text start q groups succ fk)
            (let ((old (vector-ref groups idx)))
              (vector-set! groups idx (cons start q))
              (if rest
                  (rest text (+ q n) groups succ
                        (lambda ()
                          (vector-set! groups idx old)
                          (fk)))
                  (succ (+ q n) groups
                        (lambda ()
                          (vector-set! groups idx old)
                          (fk))))))))
    (compile-rep-then-literal rep literal #f finish)))

(define (compile-seq nodes)
  (cond
    ((null? (cdr nodes))
     (compile-node (car nodes)))
    ((and (group-rep-scannable? (car nodes))
          (eq? (caadr nodes) '$char))
     (let-values (((literal rest-nodes) (take-literal (cdr nodes))))
       (compile-group-rep-then-literal (car nodes) literal rest-nodes)))
    ((and (rep-scannable? (car nodes))
          (eq? (caadr nodes) '$char))
     (let-values (((literal rest-nodes) (take-literal (cdr nodes))))
       (compile-rep-then-literal
        (car nodes) literal
        (and (pair? rest-nodes) (compile-seq rest-nodes)))))
    (else
     (let ((ma (compile-node (car nodes)))
           (rest (compile-seq (cdr nodes))))
       (lambda (text pos groups succ fk)
         (ma text pos groups
             (lambda (pos2 groups2 fk2)
               (rest text pos2 groups2 succ fk2))
             fk))))))

(define (compile-alt nodes)
  (if (null? (cdr nodes))
      (compile-node (car nodes))
      (let ((ma (compile-node (car nodes)))
            (rest (compile-alt (cdr nodes))))
        (lambda (text pos groups succ fk)
          (ma text pos groups succ
              (lambda () (rest text pos groups succ fk)))))))

;;; Repetition.  m is the compiled sub-matcher; min is exact; max is #f
;;; for unbounded.

(define (compile-rep m min max greedy)
  (cond
    ((> min 0)
     (rep-required m min max greedy))
    ((and max (zero? max))
     (lambda (text pos groups succ fk) (succ pos groups fk)))
    (greedy (rep-greedy-opt m max))
    (else (rep-lazy-opt m max))))

;; match m exactly `count` more times (all required), then succ
(define (rep-required m count max greedy)
  (if (zero? count)
      (if (and max (zero? max))
          (lambda (text pos groups succ fk) (succ pos groups fk))
          (if greedy (rep-greedy-opt m max) (rep-lazy-opt m max)))
      (lambda (text pos groups succ fk)
        (m text pos groups
           (lambda (pos2 groups2 fk2)
             (if (= pos2 pos)
                 ;; empty iteration: stop to avoid an infinite loop
                 (succ pos2 groups2 fk2)
                 ((rep-required m (- count 1)
                                (and max (- max 1)) greedy)
                  text pos2 groups2 succ fk2)))
           fk))))

;; match m between 0 and max (#f = unbounded) more times, greedily
(define (rep-greedy-opt m max)
  (if (and max (zero? max))
      (lambda (text pos groups succ fk) (succ pos groups fk))
      (lambda (text pos groups succ fk)
        (m text pos groups
           (lambda (pos2 groups2 fk2)
             (if (= pos2 pos)
                 (succ pos2 groups2 fk2)
                 ((rep-greedy-opt m (and max (- max 1)))
                  text pos2 groups2 succ fk2)))
           (lambda () (succ pos groups fk))))))

;; match m between 0 and max (#f = unbounded) more times, lazily
(define (rep-lazy-opt m max)
  (if (and max (zero? max))
      (lambda (text pos groups succ fk) (succ pos groups fk))
      (lambda (text pos groups succ fk)
        (succ pos groups
              (lambda ()
                (m text pos groups
                   (lambda (pos2 groups2 fk2)
                     (if (= pos2 pos)
                         (fk2) ; empty iteration: fail this path
                         ((rep-lazy-opt m (and max (- max 1)))
                          text pos2 groups2 succ fk2)))
                   fk))))))

(define (anchor-predicate kind)
  (case kind
    ((bol)
     (lambda (text pos)
       (or (zero? pos)
           (char=? #\newline (string-ref text (- pos 1))))))
    ((eol)
     (lambda (text pos)
       (or (= pos (string-length text))
           (char=? #\newline (string-ref text pos)))))
    ((bos)
     (lambda (text pos) (zero? pos)))
    ((eos)
     (lambda (text pos) (= pos (string-length text))))
    ((wb)
     (lambda (text pos)
       (let ((before (and (> pos 0)
                          (word-char? (string-ref text (- pos 1)))))
             (after (and (< pos (string-length text))
                         (word-char? (string-ref text pos)))))
         (not (eq? (and before #t) (and after #t))))))
    ((nwb)
     (lambda (text pos)
       (let ((before (and (> pos 0)
                          (word-char? (string-ref text (- pos 1)))))
             (after (and (< pos (string-length text))
                         (word-char? (string-ref text pos)))))
         (eq? (and before #t) (and after #t)))))
    (else
     (assertion-violation 'anchor-predicate "unknown anchor" kind))))

;;; ------------------------------------------------------------------
;;; Search driver
;;; ------------------------------------------------------------------

(define (text-contains-char? text start end c)
  (let loop ((i start))
    (and (< i end)
         (or (char=? (string-ref text i) c)
             (loop (+ i 1))))))

(define (text-contains-string? text start end needle shifts)
  (let ((n (string-length needle))
        (c0 (string-ref needle 0)))
    (if (= n 1)
        (text-contains-char? text start end c0)
        (if shifts
            (let ((last-c (string-ref needle (- n 1))))
              (let scan ((q start))
                (let ((last (+ q n -1)))
                  (if (>= last end)
                      #f
                      (let* ((ci (char->integer (string-ref text last)))
                             (skip (if (< ci 256) (vector-ref shifts ci) n)))
                        (if (and (char=? (string-ref text last) last-c)
                                 (char=? (string-ref text q) c0)
                                 (prefix-match? text q needle n))
                            #t
                            (scan (+ q skip))))))))
            (let scan ((q start))
              (cond ((> (+ q n) end) #f)
                    ((and (char=? (string-ref text q) c0)
                          (prefix-match? text q needle n))
                     #t)
                    (else (scan (+ q 1)))))))))

(define (text-contains-required? text start end required shifts)
  (if (char? required)
      (text-contains-char? text start end required)
      (text-contains-string? text start end required shifts)))

(define (make-searcher matcher ngroups . maybe-options)
  (let* ((prefix (if (null? maybe-options) #f (car maybe-options)))
        (anchor (if (or (null? maybe-options) (null? (cdr maybe-options)))
                    #f
                    (cadr maybe-options)))
        (required (if (or (null? maybe-options)
                          (null? (cdr maybe-options))
                          (null? (cddr maybe-options)))
                      #f
                      (caddr maybe-options)))
        (shifts (and prefix (make-bmh-table prefix)))
        (required-shifts (and (string? required) (make-bmh-table required))))
    (lambda (text start)
      (regexp-backtrack-counter 0)
      (let ((len (string-length text))
            (start (max 0 start)))
        (cond
          ((and required
                (not (text-contains-required?
                      text start len required required-shifts)))
           #f)
          ((nfa-program? matcher)
           (and (<= start len)
                (nfa-search matcher text start ngroups tick!)))
          ((eq? anchor 'bos)
           (and (zero? start) (try-at matcher text 0 ngroups)))
          ((and prefix (positive? (string-length prefix)))
           (search-with-prefix matcher ngroups text start len prefix anchor shifts))
          ((eq? anchor 'bol)
           (search-bol matcher ngroups text start len))
          (else
           (search-plain matcher ngroups text start len)))))))

(define (bol-at? text pos)
  (or (zero? pos)
      (char=? #\newline (string-ref text (- pos 1)))))

(define (search-bol matcher ngroups text start len)
  (let loop ((pos start))
    (cond ((> pos len) #f)
          ((bol-at? text pos)
           (or (try-at matcher text pos ngroups)
               (loop (+ pos 1))))
          (else (loop (+ pos 1))))))

(define (try-at matcher text pos ngroups)
  (let ((r (matcher text pos (make-vector ngroups #f)
                    (lambda (pos2 groups2 fk2)
                      (cons pos2 groups2))
                    (lambda () #f))))
    (cond (r
           ;; record group 0 (whole match)
           (vector-set! (cdr r) 0 (cons pos (car r)))
           r)
          (else #f))))

(define (search-plain matcher ngroups text start len)
  (let loop ((pos start))
    (if (> pos len)
        #f
        (let ((r (try-at matcher text pos ngroups)))
          (or r (loop (+ pos 1)))))))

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

(define (search-with-prefix-bmh
         matcher ngroups text start len prefix anchor shifts)
  (let* ((plen (string-length prefix))
         (first-c (string-ref prefix 0))
         (last-c (string-ref prefix (- plen 1)))
         (budget (* 2 (max 0 (- len start)))))
    (let scan ((q start) (work 0))
      (let ((last (+ q plen -1)))
        (if (>= last len)
            #f
            (let* ((ci (char->integer (string-ref text last)))
                   (skip (if (< ci 256) (vector-ref shifts ci) plen)))
              (cond
                ((not (and (char=? (string-ref text last) last-c)
                           (char=? (string-ref text q) first-c)
                           (or (not (eq? anchor 'bol)) (bol-at? text q))))
                 (scan (+ q skip) work))
                ((> (+ work plen) budget)
                 (search-prefix-kmp
                  text q len prefix anchor (make-kmp-table prefix)
                  (lambda (pos) (try-at matcher text pos ngroups))))
                ((prefix-match? text q prefix plen)
                 (let ((r (try-at matcher text q ngroups)))
                   (or r (scan (+ q skip) (+ work plen)))))
                (else
                 (scan (+ q skip) (+ work plen))))))))))

(define (search-with-prefix matcher ngroups text start len prefix . maybe-options)
  (let ((anchor (and (pair? maybe-options) (car maybe-options)))
        (shifts (and (pair? maybe-options)
                     (pair? (cdr maybe-options))
                     (cadr maybe-options))))
    (if shifts
        (search-with-prefix-bmh
         matcher ngroups text start len prefix anchor shifts)
        (let ((plen (string-length prefix))
              (c0 (string-ref prefix 0)))
          (let scan ((q start))
            (cond ((>= q len) #f)
                  ((char=? (string-ref text q) c0)
                   (if (and (or (not (eq? anchor 'bol)) (bol-at? text q))
                            (<= (+ q plen) len)
                            (prefix-match? text q prefix plen))
                       (let ((r (try-at matcher text q ngroups)))
                         (or r (scan (+ q 1))))
                       (scan (+ q 1))))
                  (else (scan (+ q 1)))))))))

)
