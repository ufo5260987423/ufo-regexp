;; -*- mode: scheme; coding: utf-8 -*-
;; Compile-time code generator for ufo-regexp.
;;
;; Turns an AST into a Scheme datum implementing the same CPS
;; backtracking protocol as the runtime engine, with specializations
;; that only code generation can afford:
;;   - character classes become 256-entry bitmap constants (ASCII),
;;     with range fallback for non-ASCII
;;   - (char/class)*,+ repetitions become tight named-let scan loops
;;     (one loop iteration per char, not 3-4 closure calls)
;;   - group indices, group-vector size, anchors and the literal
;;     prefix are all resolved at generation time
;;
;; The generated datum is spliced into user code by the (ufo regexp
;; static) macros, so the host compiler optimizes the matcher like
;; any other procedure.
;;
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp cgen)
  (export cgen-make-searcher   ; ast ngroups names -> datum
          ;; expansion-time helpers for the (ufo regexp static) macros
          parse-literal-pattern
          literal-pattern?
          strip-quote
          gen-searcher
          gen-match-expansion
          gen-fold-expansion
          rx-literal?
          has-named-groups?)
  (import (rnrs (6))
          (ufo regexp ast)
          (ufo regexp engine)
          (ufo regexp parse)
          (ufo regexp sre))

;; -- expansion-time helpers for the static macros ------------------

(define (parse-literal-pattern datum)
  (cond ((string? datum) (parse-string datum))
        ((or (symbol? datum) (char? datum) (pair? datum)) (sre->ast datum))
        (else #f)))

(define (literal-pattern? datum)
  (or (string? datum) (symbol? datum) (char? datum) (pair? datum)))

;; unwrap one layer of (quote x)
(define (strip-quote datum)
  (if (and (pair? datum) (eq? (car datum) 'quote) (pair? (cdr datum)))
      (cadr datum)
      datum))

;; parse a literal pattern and return the generated searcher datum,
;; or #f when the pattern uses features codegen does not support
(define (gen-searcher pat-datum)
  (call-with-values
      (lambda () (parse-literal-pattern pat-datum))
    (lambda (ast ngroups names-alist)
      (if (has-named-groups? names-alist)
          #f
          (cgen-make-searcher ast ngroups names-alist)))))

;; Build the expansion of (rx-match pat text [start]) as a datum.
(define (gen-match-expansion pat-datum text-datum start-datum)
  (call-with-values
      (lambda () (parse-literal-pattern pat-datum))
    (lambda (ast ngroups names-alist)
      (if (has-named-groups? names-alist)
          #f
          (list 'let (list (list 'mm (cgen-make-searcher ast ngroups names-alist)))
            (list 'let (list (list 'r (list 'mm text-datum start-datum)))
                  (list 'and 'r
                        (list 'let (list (list 'groups '(cdr r)))
                              (list 'make-match-obj
                                    text-datum
                                    '(car (vector-ref groups 0))
                                    '(car r)
                                    'groups
                                    (list 'quote names-alist))))))))))

;; Build the expansion of (rx-fold pat kons knil text) as a datum.
(define (gen-fold-expansion pat-datum kons-datum knil-datum text-datum)
  (call-with-values
      (lambda () (parse-literal-pattern pat-datum))
    (lambda (ast ngroups names-alist)
      (if (has-named-groups? names-alist)
          #f
          `(let ((mm ,(cgen-make-searcher ast ngroups names-alist)))
         (let loop ((from 0) (acc ,knil-datum))
           (let ((r (mm ,text-datum from)))
             (if (not r)
                 acc
                 (let* ((groups (cdr r))
                        (start (car (vector-ref groups 0)))
                        (end (car r)))
                   (loop (if (= start end) (+ end 1) end)
                         (,kons-datum (make-match-obj ,text-datum start end
                                                      groups ',names-alist)
                                      acc)))))))))))

;; Build a datum that evaluates to the names alist without using
;; the quote special form (avoids phase issues in generated code).
;; macro-side predicate: is this datum a compile-time-compilable pattern?
(define (rx-literal? datum)
  (or (string? datum) (char? datum) (pair? datum)))

;; named groups are not supported by the code generator yet: the
;; macros fall back to the runtime engine for those patterns
(define (has-named-groups? names) (pair? names))

;; Datum protocol: matchers and success continuations are all
;;   (lambda (pos groups fk) ...)
;; i.e. CPS with the success continuation baked in (same semantics as
;; the runtime engine in engine.sls, minus the threading of `text`,
;; which is closed over).

(define tick-action
  '(begin
     (set! steps (+ steps 1))
     (when (eqv? (bitwise-and steps 63) 0)
       (let ((lim (regexp-backtrack-limit)))
         (when (and lim (>= steps lim))
           (raise (condition
                   (make-who-condition 'regexp)
                   (make-message-condition
                    "backtrack limit exceeded (catastrophic backtracking?)")
                   (make-regexp-backtrack-limit))))))))

(define accept-action
  '(lambda (pos groups fk)
     (vector-set! groups 0 (cons (vector-ref groups 0) pos))
     pos))

(define (cgen-make-searcher ast ngroups names)
  (let* ((ast (resolve-backrefs ast names))
         (prefix (literal-prefix ast))
         (class-count 0)
         (class-env '())
         (tick tick-action)
         (accept accept-action))

    ;; -- character-class predicates (256-bitmap + range fallback) ----
    (define (class-pred cs)
      (cond ((assoc cs class-env) => cdr)
            (else
             (let ((name (string->symbol
                          (string-append "p" (number->string class-count)))))
               (set! class-count (+ class-count 1))
               (set! class-env (cons (cons cs name) class-env))
               name))))

    (define (class-pred-def cs name)
      (let ((bitmap (make-vector 256 #f))
            (hi-ranges '()))
        (for-each (lambda (r)
                    (let ((lo (char->integer (car r)))
                          (hi (char->integer (cdr r))))
                      (cond ((and (<= lo 255) (>= hi 0))
                             (do ((i (max 0 lo) (+ i 1)))
                                 ((> i (min 255 hi)))
                               (vector-set! bitmap i #t)))
                            (else (set! hi-ranges (cons r hi-ranges))))))
                  cs)
        (let ((test (if (null? hi-ranges)
                        `(and (< i 256) (vector-ref (quote ,bitmap) i))
                        `(if (< i 256)
                             (vector-ref (quote ,bitmap) i)
                             (or ,@(map (lambda (r)
                                          `(and (>= i ,(char->integer (car r)))
                                                (<= i ,(char->integer (cdr r)))))
                                        hi-ranges))))))
          `(,name (lambda (c) (let ((i (char->integer c))) ,test))))))

    ;; -- anchors -----------------------------------------------------
    (define (anchor-test kind)
      (case kind
        ((bol) '(or (zero? pos) (char=? #\newline (string-ref text (- pos 1)))))
        ((eol) '(or (= pos len) (char=? #\newline (string-ref text pos))))
        ((bos) '(zero? pos))
        ((eos) '(= pos len))
        ((wb) (let ((pw (class-pred cs:word)))
                `(let ((b (and (> pos 0) (,pw (string-ref text (- pos 1)))))
                       (a (and (< pos len) (,pw (string-ref text pos)))))
                   (not (eq? (and b #t) (and a #t))))))
        ((nwb) (let ((pw (class-pred cs:word)))
                 `(let ((b (and (> pos 0) (,pw (string-ref text (- pos 1)))))
                        (a (and (< pos len) (,pw (string-ref text pos)))))
                    (eq? (and b #t) (and a #t)))))
        (else (assertion-violation 'cgen "unknown anchor" kind))))

    ;; -- node emission ------------------------------------------------
    ;; (emit-node node k) -> matcher datum with baked success cont k
    (define (emit-node node k)
      (case (car node)
        (($epsilon) k)
        (($char)
         (let ((c (cadr node)))
           `(lambda (pos groups fk)
              (if (and (< pos len) (char=? ,c (string-ref text pos)))
                  (begin ,tick (,k (+ pos 1) groups fk))
                  (fk)))))
        (($any)
         `(lambda (pos groups fk)
            (if (and (< pos len) (not (char=? #\newline (string-ref text pos))))
                (begin ,tick (,k (+ pos 1) groups fk))
                (fk))))
        (($class)
         (let ((p (class-pred (cadr node))))
           `(lambda (pos groups fk)
              (if (and (< pos len) (,p (string-ref text pos)))
                  (begin ,tick (,k (+ pos 1) groups fk))
                  (fk)))))
        (($anchor)
         (let ((test (anchor-test (cadr node))))
           `(lambda (pos groups fk)
              (if ,test (,k pos groups fk) (fk)))))
        (($backref)
         (let ((idx (cadr node)))
           `(lambda (pos groups fk)
              (let ((g (vector-ref groups ,idx)))
                (if g
                    (let ((rlen (- (cdr g) (car g))))
                      (if (and (<= (+ pos rlen) len)
                               (let loop ((i 0))
                                 (or (= i rlen)
                                     (and (char=? (string-ref text (+ (car g) i))
                                                  (string-ref text (+ pos i)))
                                          (loop (+ i 1))))))
                          (begin ,tick (,k (+ pos rlen) groups fk))
                          (fk)))
                    (,k pos groups fk))))))
        (($seq)
         (fold-right (lambda (n kk) (emit-node n kk)) k (cdr node)))
        (($alt)
         (let ((ma (emit-node (cadr node) k))
               (rest (if (null? (cdddr node))
                         (emit-node (caddr node) k)
                         (emit-node (cons '$alt (cddr node)) k))))
           `(lambda (pos groups fk)
              (,ma pos groups (lambda () (,rest pos groups fk))))))
        (($rep) (emit-rep node k))
        (($group)
         (let* ((idx (caddr node))
                (m (emit-node (cadr node)
                              `(lambda (pos2 groups2 fk2)
                                 (let ((old (vector-ref groups2 ,idx)))
                                   (vector-set! groups2 ,idx (cons pos pos2))
                                   (,k pos2 groups2
                                       (lambda ()
                                         (vector-set! groups2 ,idx old)
                                         (fk2))))))))
           `(lambda (pos groups fk)
              (,m pos groups fk))))
        (($look)
         (let* ((positive? (caddr node))
                (mb (emit-node (cadr node)
                               `(lambda (pos2 groups2 fk2)
                                  (if ,positive?
                                      (,k pos groups2 fk2)
                                      (fk))))))
           `(lambda (pos groups fk)
              (,mb pos groups
                   (lambda ()
                     (if ,positive?
                         (fk)
                         (,k pos groups fk)))))))
        (else (assertion-violation 'emit-node "unknown AST node" node))))

    ;; -- repetition ---------------------------------------------------
    (define (emit-rep node k)
      (let ((sub (cadr node))
            (min (caddr node))
            (max (cadddr node))
            (greedy (car (cddddr node))))
        (cond
          ;; specialized: single char/class repetition -> scan loop
          ((and (memq (car sub) '($char $class))
                (or (not max) (>= max 0)))
           (emit-rep-scan sub min max greedy k))
          (else
           (let ((required
                  (let req ((i 0) (kk k))
                    (if (= i min)
                        kk
                        (req (+ i 1) (emit-node sub kk))))))
             (if max
                 (emit-opt-bounded sub (- max min) greedy required)
                 (emit-opt-unbounded sub greedy required)))))))

    ;; general unbounded optional part; REQUIRED is the matcher for the
    ;; already-unrolled required part, with baked success = this loop
    (define (emit-opt-unbounded sub greedy required)
      (if greedy
          (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                      (if (= p2 p)
                                          (,required p2 g2 f2)
                                          (loop p2 g2 f2))))))
            `(lambda (pos groups fk)
               (let loop ((p pos) (g groups) (f fk))
                 (,mb p g (lambda () (,required p g f))))))
          (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                      (if (= p2 p) (f2) (loop p2 g2 f2))))))
            `(lambda (pos groups fk)
               (let loop ((p pos) (g groups) (f fk))
                 (,required p g
                            (lambda () (,mb p g f))))))))

    (define (emit-opt-bounded sub count greedy required)
      (if greedy
          (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                      (if (= p2 p)
                                          (,required p2 g2 f2)
                                          (loop p2 g2 f2 (- count 1)))))))
            `(lambda (pos groups fk)
               (let loop ((p pos) (g groups) (f fk) (count ,count))
                 (if (<= count 0)
                     (,required p g f)
                     (,mb p g (lambda () (,required p g f)))))))
          (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                      (if (= p2 p)
                                          (f2)
                                          (loop p2 g2 f2 (- count 1)))))))
            `(lambda (pos groups fk)
               (let loop ((p pos) (g groups) (f fk) (count ,count))
                 (,required p g
                            (lambda ()
                              (if (<= count 0)
                                  (f)
                                  (,mb p g f)))))))))

    ;; specialized scan-loop repetition for ($char c) / ($class cs)
    (define (emit-rep-scan sub min max greedy k)
      (let* ((test (if (eq? (car sub) '$char)
                       `(char=? ,(cadr sub) (string-ref text j))
                       `(,(class-pred (cadr sub)) (string-ref text j))))
             (run-end `(let scan ((j pos))
                         (if (and (< j len) ,test)
                             (scan (+ j 1))
                             j))))
        (if greedy
            `(lambda (pos groups fk)
               (let ((pend ,run-end))
                 (let try ((q pend))
                   (if (< q (+ pos ,min))
                       (fk)
                       (,k q groups (lambda () (try (- q 1))))))))
            `(lambda (pos groups fk)
               (let ((pend ,run-end))
                 (let try ((q pos))
                   (if (> q pend)
                       (fk)
                       (,k q groups (lambda () (try (+ q 1)))))))))))

    ;; -- assemble the searcher ----------------------------------------
    (let* ((m (emit-node ast accept))
           (ngc (* 2 ngroups))
           (try `(lambda (pos)
                   (let ((groups (make-vector ,ngc #f)))
                     (vector-set! groups 0 pos)
                     (let ((end (,m pos groups (lambda () #f))))
                       (and end (cons end groups))))))
           (search
            (if (and prefix (positive? (string-length prefix)))
                (let ((plen (string-length prefix))
                      (c0 (string-ref prefix 0)))
                  `(let scan ((q (max 0 start0)))
                     (cond ((>= q len) #f)
                           ((char=? (string-ref text q) ,c0)
                            (if (and (<= (+ q ,plen) len)
                                     (let loop ((i 1))
                                       (or (>= i ,plen)
                                           (and (char=? (string-ref text (+ q i))
                                                        (string-ref ,prefix i))
                                                (loop (+ i 1))))))
                                (let ((r (,try q)))
                                  (or r (scan (+ q 1))))
                                (scan (+ q 1))))
                           (else (scan (+ q 1))))))
                `(let search ((p (max 0 start0)))
                   (cond ((> p len) #f)
                         ((,try p))
                         (else (search (+ p 1)))))))
           (pred-defs (map (lambda (entry)
                             (class-pred-def (car entry) (cdr entry)))
                           (reverse class-env))))
      `(lambda (text start0)
         (let ((len (string-length text))
               (steps 0))
           (letrec (,@pred-defs
                    (try ,try))
             ,search)))))

)
)
