;; -*- mode: scheme; coding: utf-8 -*-
;; Backtracking matching engine for ufo-regexp.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp engine)
  (export
    ;; parameters
    regexp-backtrack-limit regexp-backtrack-counter
    ;; regexp and match record types
    regexp-obj regexp-obj? make-regexp-obj
    regexp-obj-source regexp-obj-ngroups regexp-obj-names regexp-obj-matcher
    match-obj match-obj? make-match-obj
    match-obj-text match-obj-start match-obj-end
    match-obj-groups match-obj-names
    ;; compilation and search
    compile-ast            ; ast ngroups names -> matcher
    make-searcher          ; matcher ngroups -> (text start) -> (cons end groups) | #f
    resolve-group-index    ; names group -> index or #f
    )
  (import (rnrs (6)) (only (chezscheme) make-parameter) (ufo regexp ast))

;;; ------------------------------------------------------------------
;;; Parameters
;;; ------------------------------------------------------------------

;; Maximum number of "steps" (primitive character checks) before the
;; engine raises a &regexp-backtrack-limit condition.  #f = unlimited.
(define regexp-backtrack-limit (make-parameter 10000000))

(define regexp-backtrack-counter (make-parameter 0))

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

;; Replace named backreferences by group indices (error on unknown names).
(define (resolve-backrefs node names)
  (case (car node)
    (($epsilon $char $any $class $anchor) node)
    (($backref)
     (let ((key (cadr node)))
       (if (integer? key)
           node
           (cond ((assq key names)
                  => (lambda (p) (make-$backref (cdr p))))
                 (else (raise-regexp-parse-error
                        "unknown group name in backreference" key))))))
    (($seq) (cons '$seq (map (lambda (n) (resolve-backrefs n names)) (cdr node))))
    (($alt) (cons '$alt (map (lambda (n) (resolve-backrefs n names)) (cdr node))))
    (($rep) (list '$rep (resolve-backrefs (cadr node) names)
                    (caddr node) (cadddr node) (car (cddddr node))))
    (($group) (list '$group (resolve-backrefs (cadr node) names) (caddr node)))
    (($look) (list '$look (resolve-backrefs (cadr node) names) (caddr node)))
    (else node)))

;; Compile an AST to a top-level matcher (5 arguments).
(define (compile-ast ast ngroups names)
  (compile-node (resolve-backrefs ast names)))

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
              (succ pos2 (vector-copy-with groups2 idx (cons pos pos2)) fk2))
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

(define (vector-copy-with vec idx val)
  (let* ((n (vector-length vec))
         (g (make-vector n #f)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! g i (vector-ref vec i))
        (loop (+ i 1))))
    (vector-set! g idx val)
    g))

(define (compile-seq nodes)
  (if (null? (cdr nodes))
      (compile-node (car nodes))
      (let ((ma (compile-node (car nodes)))
            (rest (compile-seq (cdr nodes))))
        (lambda (text pos groups succ fk)
          (ma text pos groups
              (lambda (pos2 groups2 fk2)
                (rest text pos2 groups2 succ fk2))
              fk)))))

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

(define (make-searcher matcher ngroups)
  (lambda (text start)
    (regexp-backtrack-counter 0)
    (let ((len (string-length text)))
      (let loop ((pos (max 0 start)))
        (if (> pos len)
            #f
            (let ((r (matcher text pos (make-vector ngroups #f)
                              (lambda (pos2 groups2 fk2)
                                (cons pos2 groups2))
                              (lambda () #f))))
              (cond (r
                     ;; record group 0 (whole match)
                     (vector-set! (cdr r) 0 (cons pos (car r)))
                     r)
                    (else (loop (+ pos 1))))))))))

)
