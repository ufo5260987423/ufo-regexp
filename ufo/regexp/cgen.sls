;; -*- mode: scheme; coding: utf-8 -*-
;; Compile-time code generator for ufo-regexp.
;;
;; Turns an AST into a Scheme datum implementing the same CPS
;; backtracking protocol, with specializations that only code generation
;; can afford:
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
          gen-boolean-searcher
          gen-span-searcher
          gen-fold-searcher
          gen-anchored-searcher
          gen-anchored-boolean-searcher
          gen-regexp-object
          cgen-make-anchored
          lexer-rule-matcher
          lexer-rule-thunk
          lexer-rule-info
          literal-pattern-text
          lexer-literal-group
          make-lexer-dispatch
          rx-template->sre
          gen-replace
          gen-replace-all
          gen-split
          gen-match-expansion
          gen-fold-expansion
          rx-literal?
          pattern-nullable?
          has-named-groups?)
  (import (rnrs (6))
          (only (srfi :13 strings) string-index)
          (ufo regexp ast)
          (ufo regexp engine)
          (ufo regexp dfa)
          (ufo regexp parse)
          (ufo regexp sre))

(define (parse-literal-pattern datum)
  (cond ((string? datum) (parse-string datum))
        ((or (symbol? datum) (char? datum) (pair? datum)) (sre->ast datum))
        (else #f)))

(define (names->datum names-alist)
  (if (null? names-alist)
      '(list)
      (cons 'list
            (map (lambda (p)
                   (list 'cons
                         (list 'string->symbol (symbol->string (car p)))
                         (cdr p)))
                 names-alist))))

(define (rx-literal? datum)
  (or (string? datum)
      (char? datum)
      (and (pair? datum) (not (eq? (car datum) 'regexp)))))

(define (has-named-groups? names) (pair? names))

(define (tree-contains-symbol? datum symbol)
  (cond ((symbol? datum) (eq? datum symbol))
        ((pair? datum)
         (or (tree-contains-symbol? (car datum) symbol)
             (tree-contains-symbol? (cdr datum) symbol)))
        (else #f)))

(define (fold-match-unused? kons)
  (and (pair? kons)
       (eq? (car kons) 'lambda)
       (pair? (cdr kons))
       (pair? (cadr kons))
       (symbol? (caadr kons))
       (pair? (cdadr kons))
       (symbol? (cadadr kons))
       (null? (cddadr kons))
       (not (tree-contains-symbol? (cddr kons) (caadr kons)))))

(define (reentrant-group-flags ast ngroups)
  (let ((flags (make-vector ngroups #f)))
    (let walk ((node ast) (reentrant? #f))
      (case (car node)
        (($seq $alt)
         (for-each (lambda (child) (walk child reentrant?)) (cdr node)))
        (($rep $look $lookbehind)
         (walk (cadr node) #t))
        (($atomic)
         (walk (cadr node) reentrant?))
        (($define)
         (walk (cadr node) #t))
        (($condition)
         (when (eq? (caadr node) 'assert)
           (walk (cadadr node) #t))
         (walk (caddr node) reentrant?)
         (walk (cadddr node) reentrant?))
        (($group)
         (when reentrant?
           (vector-set! flags (caddr node) #t))
         (walk (cadr node) reentrant?))
        (else #f)))
    flags))

(define adaptive-required-threshold 32)

(define (ast-any? pred node)
  (and (pair? node)
       (or (pred node)
           (let loop ((children (cdr node)))
             (cond ((pair? children)
                    (or (ast-any? pred (car children))
                        (loop (cdr children))))
                   (else #f))))))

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

(define (nullable? node)
  (case (car node)
    (($epsilon $anchor $look $lookbehind $backref $verb $define) #t)
    (($condition) (or (nullable? (caddr node)) (nullable? (cadddr node))))
    (($char $any $class) #f)
    (($seq) (for-all nullable? (cdr node)))
    (($alt) (exists nullable? (cdr node)))
    (($rep) (or (= (caddr node) 0) (nullable? (cadr node))))
    (($group $atomic) (nullable? (cadr node)))
    (else #f)))

(define (first-set node)
  (case (car node)
    (($epsilon $anchor $look $lookbehind $verb $define) '())
    (($condition)
     (let ((yes (first-set (caddr node)))
           (no (first-set (cadddr node))))
       (and yes no (charset-union2 yes no))))
    (($backref $recurse) #f)
    (($char) (charset-of-char (cadr node)))
    (($class) (cadr node))
    (($any) cs:dot)
    (($group $atomic) (first-set (cadr node)))
    (($rep) (first-set (cadr node)))
    (($seq)
     (let loop ((nodes (cdr node)) (acc '()))
       (cond ((null? nodes) acc)
             ((nullable? (car nodes))
              (let ((fs (first-set (car nodes))))
                (if fs (loop (cdr nodes) (charset-union2 acc fs)) #f)))
             (else
              (let ((fs (first-set (car nodes))))
                (and fs (charset-union2 acc fs)))))))
    (($alt)
     (let loop ((nodes (cdr node)) (acc '()))
       (cond ((null? nodes) acc)
             (else (let ((fs (first-set (car nodes))))
                     (and fs (loop (cdr nodes) (charset-union2 acc fs))))))))))

(define (charset-union2 a b)
  (charset-normalize (append a b)))

(define (capture-usage-mask ast ngroups)
  (let ((mask (make-vector ngroups #f)))
    (let walk ((node ast))
      (case (car node)
        (($backref) (vector-set! mask (cadr node) #t))
        (($seq $alt) (for-each walk (cdr node)))
        (($rep $group $look $lookbehind $atomic $define) (walk (cadr node)))
        (($condition)
         (when (eq? (caadr node) 'group)
           (vector-set! mask (cadadr node) #t))
         (when (eq? (caadr node) 'assert)
           (walk (cadadr node)))
         (walk (caddr node))
         (walk (cadddr node)))
        (else #f)))
    mask))

(define (merge-capture-masks! mask extra)
  (let loop ((i 0))
    (when (< i (vector-length mask))
      (when (vector-ref extra i)
        (vector-set! mask i #t))
      (loop (+ i 1))))
  mask)

(define (capture-mask-any? mask)
  (let loop ((i 1))
    (and (< i (vector-length mask))
         (or (vector-ref mask i) (loop (+ i 1))))))

(define accept-action
  '(lambda (pos groups fk)
     (vector-set! groups 1 pos)
     pos))

(define accept-end-action
  '(lambda (pos groups fk) pos))

(define (cgen-range-test ranges)
  (if (< (length ranges) 8)
      `(or ,@(map (lambda (r)
                    `(and (>= i ,(char->integer (car r)))
                          (<= i ,(char->integer (cdr r)))))
                  ranges))
      (let ((bounds (list->vector
                     (apply append
                            (map (lambda (r)
                                   (list (char->integer (car r))
                                         (char->integer (cdr r))))
                                 ranges)))))
        `(let loop ((lo 0) (hi ,(length ranges)))
           (and (< lo hi)
                (let* ((mid (bitwise-arithmetic-shift-right (+ lo hi) 1))
                       (j (* mid 2)))
                  (cond
                    ((< i (vector-ref (quote ,bounds) j)) (loop lo mid))
                    ((> i (vector-ref (quote ,bounds) (+ j 1)))
                     (loop (+ mid 1) hi))
                    (else #t))))))))

(define (collect-captures node)
  (cond ((not (pair? node)) '())
        ((eq? (car node) '$group)
         (cons (caddr node)
               (let loop ((children (cdr node)) (out '()))
                 (cond ((pair? children)
                        (loop (cdr children)
                              (append (collect-captures (car children)) out)))
                       (else out)))))
        (else
         (let loop ((children (cdr node)) (out '()))
           (cond ((pair? children)
                  (loop (cdr children)
                        (append (collect-captures (car children)) out)))
                 (else out))))))

(define (capture-indices node)
  (let loop ((candidates (collect-captures node)) (out '()))
    (if (null? candidates)
        (reverse out)
        (let ((index (car candidates)))
          (if (memv index out)
              (loop (cdr candidates) out)
              (loop (cdr candidates) (cons index out)))))))

(define (atomic-log-required? node)
  (or (ast-any? (lambda (n) (eq? (car n) '$recurse)) node)
      (> (length (capture-indices node)) 2)))

(define (atomic-saved-bindings indices new-name)
  (let loop ((xs indices) (out '()))
    (if (null? xs)
        (reverse out)
        (let ((index (car xs)))
          (loop (cdr xs)
                (cons (list index (new-name) (new-name)) out))))))

(define (atomic-restore-forms saved)
  (let loop ((xs saved) (out '()))
    (if (null? xs)
        (reverse out)
        (let* ((entry (car xs))
               (index (car entry))
               (old-s (cadr entry))
               (old-e (caddr entry)))
          (loop (cdr xs)
                (cons `(begin
                         (vector-set! groups ,(* index 2) ,old-s)
                         (vector-set! groups ,(+ (* index 2) 1) ,old-e))
                      out))))))

(define (atomic-init-forms saved)
  (let loop ((xs saved) (vars '()) (args '()))
    (if (null? xs)
        (cons (reverse vars) (reverse args))
        (let* ((entry (car xs))
               (index (car entry))
               (old-s (cadr entry))
               (old-e (caddr entry)))
          (loop (cdr xs)
                (cons old-s (cons old-e vars))
                (cons `(vector-ref groups ,(* index 2))
                      (cons `(vector-ref groups ,(+ (* index 2) 1)) args)))))))

(define (cgen-make-searcher ast ngroups names . maybe-anchored)
  (let* ((anchored? (and (pair? maybe-anchored) (car maybe-anchored)))
         (result-mode (if (or (null? maybe-anchored)
                              (null? (cdr maybe-anchored)))
                          'full
                          (cadr maybe-anchored)))
         (full-result? (eq? result-mode 'full))
         (external-state?
          (and (>= (length maybe-anchored) 4)
               (car (cdddr maybe-anchored))))
         (ast (resolve-backrefs ast names ngroups))
         (capture-mask
          (cond ((and (pair? maybe-anchored)
                      (pair? (cdr maybe-anchored))
                      (pair? (cddr maybe-anchored))
                      (caddr maybe-anchored))
                 (caddr maybe-anchored))
                (full-result? (make-vector ngroups #t))
                (else (capture-usage-mask ast ngroups))))
         (capture-state? (or full-result? (capture-mask-any? capture-mask)))
         (capture-logging?
          (and capture-state?
               (ast-any? (lambda (n)
                           (and (eq? (car n) '$atomic)
                                (atomic-log-required? (cadr n))))
                         ast)))
         (reentrant-groups
          (let ((flags (reentrant-group-flags ast ngroups)))
            (when (ast-any? (lambda (n) (eq? (car n) '$recurse)) ast)
              (vector-fill! flags #t))
            flags))
         (prefix (literal-prefix ast))
         (ci-prefix (and (not prefix) (caseless-literal-prefix ast)))
         (anchor (leading-anchor ast))
         (required
          (and (not (ast-any?
                     (lambda (n) (memq (car n) '($condition $recurse $verb)))
                     ast))
               (required-string ast)))
         (adaptive-required (and (catastrophe-free? ast) required))
         (class-count 0)
         (class-env '())
         (gpos-count 0)
         (look-fail-count 0)
         (rep-loop-count 0)
         (recursion-count 0)
         (recursion-env '())
         (recursion-defs '())
         (recursion-tracking
          (cond
            ((ast-any? (lambda (n)
                         (and (eq? (car n) '$condition)
                              (eq? (caadr n) 'recurse)
                              (positive? (cadadr n))))
                       ast)
             'groups)
            ((ast-any? (lambda (n)
                         (and (eq? (car n) '$condition)
                              (eq? (caadr n) 'recurse)))
                       ast)
             'depth)
            (else #f)))
         (tick (if (catastrophe-free? ast) '#f tick-action))
         (accept (if full-result? accept-action accept-end-action)))

    ;; unique names for generated binders (avoid shadowing between
    ;; nested groups / lookaheads in the baked-k protocol)
    (define (new-gpos!)
      (let ((n gpos-count))
        (set! gpos-count (+ n 1))
        (string->symbol (string-append "gpos-" (number->string n)))))

    (define (new-look-fail!)
      (let ((n look-fail-count))
        (set! look-fail-count (+ n 1))
        (string->symbol (string-append "look-fail-" (number->string n)))))

    (define (new-rep-loop!)
      (let ((n rep-loop-count))
        (set! rep-loop-count (+ n 1))
        (string->symbol (string-append "rep-loop-" (number->string n)))))

    (define (new-recursion!)
      (let ((n recursion-count))
        (set! recursion-count (+ n 1))
        (string->symbol (string-append "recursion-" (number->string n)))))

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
                               (vector-set! bitmap i #t))
                             (when (> hi 255)
                               (set! hi-ranges
                                     (cons (cons (integer->char 256) (cdr r))
                                           hi-ranges))))
                            (else (set! hi-ranges (cons r hi-ranges))))))
                  cs)
        (let ((test (if (null? hi-ranges)
                        `(and (< i 256) (vector-ref (quote ,bitmap) i))
                        `(if (< i 256)
                             (vector-ref (quote ,bitmap) i)
                             ,(cgen-range-test (reverse hi-ranges))))))
          `(,name (lambda (c) (let ((i (char->integer c))) ,test))))))

    ;; -- anchors -----------------------------------------------------
    (define (anchor-test kind)
      (case kind
        ((bol) '(or (zero? pos) (char=? #\newline (string-ref text (- pos 1)))))
        ((eol) '(or (= pos len) (char=? #\newline (string-ref text pos))))
        ((bos) '(zero? pos))
        ((eos) '(= pos len))
        ((eos-newline)
         '(or (= pos len)
              (and (= pos (- len 1))
                   (< pos len)
                   (char=? #\newline (string-ref text pos)))))
        ((wb) (let ((pw (class-pred cs:word)))
                `(let ((b (and (> pos 0) (,pw (string-ref text (- pos 1)))))
                       (a (and (< pos len) (,pw (string-ref text pos)))))
                   (not (eq? (and b #t) (and a #t))))))
        ((nwb) (let ((pw (class-pred cs:word)))
                 `(let ((b (and (> pos 0) (,pw (string-ref text (- pos 1)))))
                        (a (and (< pos len) (,pw (string-ref text pos)))))
                    (eq? (and b #t) (and a #t)))))
        (else (assertion-violation 'cgen "unknown anchor" kind))))

;; ------------------------------------------------------------------
;; B3: alternation first-character dispatch
;; ------------------------------------------------------------------

(define (ranges-overlap? a b)
  (and (char<=? (car a) (cdr b))
       (char<=? (car b) (cdr a))))

(define (charsets-disjoint? a b)
  (not (exists (lambda (ra)
                 (exists (lambda (rb) (ranges-overlap? ra rb)) b))
               a)))

(define (charsets-pairwise-disjoint? sets)
  (let loop ((sets sets))
    (or (null? sets)
        (and (for-all (lambda (s) (charsets-disjoint? (car sets) s)) (cdr sets))
             (loop (cdr sets))))))

;; compile an alternation: when every branch has a known, non-empty,
;; pairwise-disjoint first-character set and no branch matches empty,
;; dispatch on the first character; otherwise try branches in order.
(define (emit-alt nodes k)
  (let ((fss (map first-set nodes)))
    (if (and (for-all values fss)
             (not (exists nullable? nodes))
             (for-all pair? fss)
             (charsets-pairwise-disjoint? fss))
        (let ((branches (map (lambda (n) (emit-node n k)) nodes)))
          `(lambda (pos groups fk)
             (if (>= pos len)
                 (fk)
                 (let ((c (string-ref text pos)))
                   (cond
                     ,@(map (lambda (fs br)
                              `((,(class-pred fs) c)
                                (,br pos groups fk)))
                            fss branches)
                     (else (fk)))))))
        (let loop ((ns nodes))
          (if (null? (cdr ns))
              (emit-node (car ns) k)
              (let ((ma (emit-node (car ns) k))
                    (rest (loop (cdr ns))))
                `(lambda (pos groups fk)
                   (,ma pos groups (lambda () (,rest pos groups fk))))))))))

;; B1: group maximal runs of consecutive $char in a sequence into
;; fused ($lit "...") nodes so they compile to a single check
(define (fuse-literals nodes)
  (let loop ((nodes nodes) (run '()) (acc '()))
    (define (flush-run!)
      (unless (null? run)
        (let ((s (list->string (reverse run))))
          (set! acc (cons (if (= 1 (string-length s))
                              ($char (string-ref s 0))
                              (list '$lit s))
                          acc)))
        (set! run '())))
    (cond ((null? nodes)
           (flush-run!)
           (reverse acc))
          ((eq? (caar nodes) '$char)
           (loop (cdr nodes) (cons (cadar nodes) run) acc))
          (else
           (flush-run!)
           (loop (cdr nodes) '() (cons (car nodes) acc))))))

(define (emit-seq nodes k)
  ;; right fold: (car ns) is compiled with the compilation of the
  ;; rest as its continuation
  (let loop ((ns (fuse-literals nodes)))
    (cond ((null? ns) k)
          ((and (pair? (cdr ns))
                (eq? (caar ns) '$group)
                (rep-scannable? (cadr (car ns)))
                (literal-node? (cadr ns))
                (possessive-rep-follow? (cadr (car ns)) (cadr ns)))
           (emit-group (car ns) (loop (cddr ns)) (cadr ns)))
          ((and (pair? (cdr ns))
                (rep-scannable? (car ns))
                (literal-node? (cadr ns)))
           (emit-rep-then-lit (car ns) (cadr ns) (loop (cddr ns))))
          (else
           (emit-node (car ns) (loop (cdr ns)))))))

;; B2: does this node match exactly one fixed string? (used to scan
;; multi-char repetitions such as (?:abc)+)
(define (fixed-string node)
  (cond ((eq? (car node) '$char)
         (string (cadr node)))
        ((eq? (car node) '$atomic)
         (fixed-string (cadr node)))
        ((eq? (car node) '$lit)
         (cadr node))
        ((and (eq? (car node) '$seq)
              (for-all (lambda (n) (eq? (car n) '$char)) (cdr node)))
         (list->string (map cadr (cdr node))))
        (else #f)))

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
        (($lit)
         (let ((s (cadr node))
               (n (string-length (cadr node))))
           `(lambda (pos groups fk)
              (if (and (<= (+ pos ,n) len)
                       (let loop ((i 0))
                         (or (>= i ,n)
                             (and (char=? (string-ref text (+ pos i))
                                          (string-ref ,s i))
                                  (loop (+ i 1))))))
                  (begin ,tick (,k (+ pos ,n) groups fk))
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
         (let* ((idx (cadr node))
                (s0 (+ idx idx))
                (s1 (+ idx idx 1)))
           `(lambda (pos groups fk)
              (if (>= (vector-ref groups ,s0) 0)
                  (let* ((gstart (vector-ref groups ,s0))
                         (glen (- (vector-ref groups ,s1) gstart)))
                    (if (and (<= (+ pos glen) len)
                             (let loop ((i 0))
                               (or (= i glen)
                                   (and (,(if (and (pair? (cddr node)) (caddr node))
                                              'char-ci=? 'char=?)
                                         (string-ref text (+ gstart i))
                                         (string-ref text (+ pos i)))
                                        (loop (+ i 1))))))
                        (begin ,tick (,k (+ pos glen) groups fk))
                        (fk)))
                  (,k pos groups fk)))))
        (($seq)
         (emit-seq (cdr node) k))
        (($alt)
         (emit-alt (cdr node) k))
        (($rep) (emit-rep node k))
        (($group) (emit-group node k #f))
        (($atomic) (emit-atomic (cadr node) k))
        (($condition) (emit-condition node k))
        (($recurse) (emit-recursion (cadr node) k))
        (($define) k)
        (($verb) (emit-verb (cadr node) k))
        (($look)
         ;; The look's input position and failure continuation need
         ;; unique names: body matchers also bind `pos` and `fk`.
         (let* ((positive? (caddr node))
                (pos-name (new-gpos!))
                (fail-name (new-look-fail!))
                (mb (emit-node (cadr node)
                               `(lambda (pos2 groups2 fk2)
                                  (if ,positive?
                                      (,k ,pos-name groups2 fk2)
                                      (,fail-name))))))
           `(lambda (,pos-name groups fk)
              (let ((,fail-name fk))
                (,mb ,pos-name groups
                     (lambda ()
                       (if ,positive?
                           (,fail-name)
                           (,k ,pos-name groups ,fail-name))))))))
        (($lookbehind)
         (let ((literal (fixed-string (cadr node))))
           (if literal
               (let* ((positive? (caddr node))
                      (width (string-length literal))
                      (pos-name (new-gpos!))
                      (fail-name (new-look-fail!))
                      (matches
                       `(and (>= ,pos-name ,width)
                             (let loop ((i 0))
                               (or (>= i ,width)
                                   (and (char=? (string-ref text
                                                             (+ ,pos-name ,(- width) i))
                                                (string-ref ,literal i))
                                        (loop (+ i 1))))))))
                 `(lambda (,pos-name groups fk)
                    (let ((,fail-name fk))
                      (if ,matches
                          ,(if positive?
                               `(,k ,pos-name groups ,fail-name)
                               `(,fail-name))
                          ,(if positive?
                               `(,fail-name)
                               `(,k ,pos-name groups ,fail-name))))))
               (let* ((positive? (caddr node))
                      (width (cadddr node))
                      (pos-name (new-gpos!))
                      (fail-name (new-look-fail!))
                      (mb (emit-node (cadr node)
                                     `(lambda (pos2 groups2 fk2)
                                        (if (= pos2 ,pos-name)
                                            (if ,positive?
                                                (,k ,pos-name groups2 fk2)
                                                (,fail-name))
                                            (fk2))))))
                 `(lambda (,pos-name groups fk)
                    (let ((,fail-name fk))
                      (if (>= ,pos-name ,width)
                          (,mb (- ,pos-name ,width) groups
                               (lambda ()
                                 (if ,positive?
                                     (,fail-name)
                                     (,k ,pos-name groups ,fail-name))))
                          (if ,positive?
                              (,fail-name)
                              (,k ,pos-name groups ,fail-name)))))))))
        (else (assertion-violation 'emit-node "unknown AST node" node))))

    (define (emit-atomic node k)
      (let ((fail-name (new-look-fail!))
            (indices (capture-indices node)))
        (cond
          ((and capture-state? (atomic-log-required? node))
           (let ((old-head (new-gpos!))
                 (old-depth (new-gpos!)))
             (let* ((success
                     `(lambda (pos2 groups2 fk2)
                        (set! atomic-depth ,old-depth)
                        (,k pos2 groups2
                            (lambda ()
                              (%restore-capture-log ,old-head)
                              (set! atomic-depth ,old-depth)
                              (,fail-name)))))
                    (m (emit-node node success)))
               `(lambda (pos groups ,fail-name)
                  (let ((,old-head log-head)
                        (,old-depth atomic-depth))
                    (set! atomic-depth (+ ,old-depth 1))
                    (,m pos groups
                        (lambda ()
                          (%restore-capture-log ,old-head)
                          (set! atomic-depth ,old-depth)
                          (,fail-name))))))))
          ((or (null? indices) (not capture-state?))
           `(lambda (pos groups ,fail-name)
              (,(emit-node node
                           `(lambda (pos2 groups2 fk2)
                              (,k pos2 groups2 ,fail-name)))
               pos groups ,fail-name)))
          (else
           (let* ((saved (atomic-saved-bindings indices new-gpos!))
                  (restore
                   `(begin
                      ,@(atomic-restore-forms saved)))
                  (success
                   `(lambda (pos2 groups2 fk2)
                      (,k pos2 groups2
                          (lambda ()
                            ,restore
                            (,fail-name)))))
                  (init (atomic-init-forms saved))
                  (m (emit-node node success)))
             `(lambda (pos groups ,fail-name)
                ((lambda (,@(car init))
                   (,m pos groups
                       (lambda ()
                         ,restore
                         (,fail-name))))
                 ,@(cdr init))))))))

    (define (find-group node index)
      (cond ((not (pair? node)) #f)
            ((and (eq? (car node) '$group) (= (caddr node) index)) node)
            (else
             (let loop ((children (cdr node)))
               (cond ((pair? children)
                      (or (find-group (car children) index)
                          (loop (cdr children))))
                     (else #f))))))

    (define (group-in-definition? node index defined?)
      (cond ((not (pair? node)) #f)
            ((and (eq? (car node) '$group) (= (caddr node) index)) defined?)
            ((eq? (car node) '$define)
             (group-in-definition? (cadr node) index #t))
            (else
             (let loop ((children (cdr node)))
               (cond ((pair? children)
                      (or (group-in-definition? (car children) index defined?)
                          (loop (cdr children))))
                     (else #f))))))

    (define (recursion-name key)
      (cond ((assv key recursion-env) => cdr)
            (else
             (let* ((name (new-recursion!))
                    (group (and (positive? key) (find-group ast key)))
                    (target
                     (cond ((zero? key) ast)
                           ((not group)
                            (raise-regexp-parse-error
                             "recursion refers to a non-existent group" key))
                           ((group-in-definition? ast key #f) (cadr group))
                           (else group))))
               (set! recursion-env (cons (cons key name) recursion-env))
               (let ((body (emit-node target 'k)))
                 (set! recursion-defs
                       (cons `(,name (lambda (pos groups fk k)
                                       (,body pos groups fk)))
                             recursion-defs)))
               name))))

    (define (emit-recursion key k)
      (let ((name (recursion-name key)))
        `(lambda (pos groups fk)
           (begin ,tick
             ,(cond
                ((not recursion-tracking)
                 `(,name pos groups fk ,k))
                ((eq? recursion-tracking 'depth)
                 `(let ((old active-depth))
                    (set! active-depth (+ old 1))
                    (,name pos groups
                           (lambda ()
                             (set! active-depth old)
                             (fk))
                           (lambda (pos2 groups2 fk2)
                             (set! active-depth old)
                             (,k pos2 groups2
                                 (lambda ()
                                   (set! active-depth (+ old 1))
                                   (fk2)))))))
                (else
                 `(let ((old active-depth))
                    (when (= old (vector-length active-calls))
                      (let ((new (make-vector (* 2 old) 0)))
                        (let loop ((i 0))
                          (when (< i old)
                            (vector-set! new i (vector-ref active-calls i))
                            (loop (+ i 1))))
                        (set! active-calls new)))
                    (vector-set! active-calls old ,key)
                    (set! active-depth (+ old 1))
                    (,name pos groups
                           (lambda ()
                             (set! active-depth old)
                             (fk))
                           (lambda (pos2 groups2 fk2)
                             (set! active-depth old)
                             (,k pos2 groups2
                                 (lambda ()
                                   (vector-set! active-calls old ,key)
                                   (set! active-depth (+ old 1))
                                   (fk2))))))))))))

    (define (emit-condition node k)
      (let ((test (cadr node))
            (yes (emit-node (caddr node) k))
            (no (emit-node (cadddr node) k)))
        (case (car test)
          ((group)
           `(lambda (pos groups fk)
              (if (>= (vector-ref groups ,(* 2 (cadr test))) 0)
                  (,yes pos groups fk)
                  (,no pos groups fk))))
          ((recurse)
           `(lambda (pos groups fk)
              (if ,(if (zero? (cadr test))
                       (if recursion-tracking '(positive? active-depth) #f)
                       `(let loop ((i 0))
                          (and (< i active-depth)
                               (or (= ,(cadr test) (vector-ref active-calls i))
                                   (loop (+ i 1))))))
                  (,yes pos groups fk)
                  (,no pos groups fk))))
          ((assert)
           (let* ((positive? (caddr test))
                  (pos-name (new-gpos!))
                  (chosen (if positive? yes no))
                  (other (if positive? no yes))
                  (body (emit-node
                         (cadr test)
                         `(lambda (pos2 groups2 fk2)
                            (,chosen ,pos-name groups2 fk)))))
             `(lambda (,pos-name groups fk)
                (,body ,pos-name groups
                       (lambda () (,other ,pos-name groups fk))))))
          (else (assertion-violation 'cgen "unknown condition" test)))))

    (define (emit-verb kind k)
      (case kind
        ((fail) '(lambda (pos groups fk) (fk)))
        ((accept) `(lambda (pos groups fk) (,accept pos groups fk)))
        ((prune)
         `(lambda (pos groups fk)
            (,k pos groups (lambda () #f))))
        ((commit)
         `(lambda (pos groups fk)
            (,k pos groups (lambda () (raise commit-marker)))))
        ((skip)
         `(lambda (pos groups fk)
            (,k pos groups (lambda () (raise (cons skip-marker pos))))))
        (else (assertion-violation 'cgen "unknown backtracking verb" kind))))

    (define (emit-group node k follow)
      (let ((sub (cadr node))
            (next-k (if follow (emit-node follow k) k)))
        ;; C1-full: frame-slot capture -- write two fixnums into the
        ;; flat groups vector, with -1 for an unmatched group.
        ;; Only groups under repetition/lookaround can have live old
        ;; state when entered; other groups just clear participation
        ;; on backtracking.  `gp` is fresh to avoid nested shadowing.
        (if (not (vector-ref capture-mask (caddr node)))
            (if follow
                (emit-possessive-rep-scan sub next-k)
                (emit-node sub next-k))
            (let* ((idx (caddr node))
                   (s0 (+ idx idx))
                   (s1 (+ idx idx 1))
                   (gp (new-gpos!))
                   (finish
                    (if (vector-ref reentrant-groups idx)
                        `(lambda (pos2 groups2 fk2)
                           (let ((old-s (vector-ref groups2 ,s0))
                                 (old-e (vector-ref groups2 ,s1)))
                             (when (> atomic-depth 0) (log-capture! ,s0))
                             (vector-set! groups2 ,s0 ,gp)
                             (vector-set! groups2 ,s1 pos2)
                             (,next-k pos2 groups2
                                 (lambda ()
                                   (vector-set! groups2 ,s0 old-s)
                                   (vector-set! groups2 ,s1 old-e)
                                   (fk2)))))
                        `(lambda (pos2 groups2 fk2)
                           (when (> atomic-depth 0) (log-capture! ,s0))
                           (vector-set! groups2 ,s0 ,gp)
                           (vector-set! groups2 ,s1 pos2)
                           (,next-k pos2 groups2
                               (lambda ()
                                 (vector-set! groups2 ,s0 -1)
                                 (fk2))))))
                   (m (if follow
                          (emit-possessive-rep-scan sub finish)
                          (emit-node sub finish))))
              `(lambda (,gp groups fk)
                 (,m ,gp groups fk))))))

    ;; -- repetition ---------------------------------------------------
    (define (emit-rep node k)
      (let ((sub (cadr node))
            (min (caddr node))
            (max (cadddr node))
            (greedy (car (cddddr node))))
        (cond
          ;; B2: multi-char fixed-string repetition -> scan loop
          ((and (fixed-string sub)
                (or (not max) (>= max 0))
                (> (string-length (fixed-string sub)) 1))
           (emit-rep-scan-str (fixed-string sub) min max greedy k))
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
      (let ((loop-name (new-rep-loop!)))
        (if greedy
            (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                        (if (= p2 p)
                                            (,required p2 g2 f2)
                                            (,loop-name p2 g2 f2))))))
              `(lambda (pos groups fk)
                 (let ,loop-name ((p pos) (g groups) (f fk))
                   (,mb p g (lambda () (,required p g f))))))
            (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                        (if (= p2 p)
                                            (f2)
                                            (,loop-name p2 g2 f2))))))
              `(lambda (pos groups fk)
                 (let ,loop-name ((p pos) (g groups) (f fk))
                   (,required p g
                              (lambda () (,mb p g f)))))))))

    (define (emit-opt-bounded sub count greedy required)
      (let ((loop-name (new-rep-loop!)))
        (if greedy
            (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                        (if (= p2 p)
                                            (,required p2 g2 f2)
                                            (,loop-name p2 g2 f2 (- count 1)))))))
              `(lambda (pos groups fk)
                 (let ,loop-name ((p pos) (g groups) (f fk) (count ,count))
                   (if (<= count 0)
                       (,required p g f)
                       (,mb p g (lambda () (,required p g f)))))))
            (let ((mb (emit-node sub `(lambda (p2 g2 f2)
                                        (if (= p2 p)
                                            (f2)
                                            (,loop-name p2 g2 f2 (- count 1)))))))
              `(lambda (pos groups fk)
                 (let ,loop-name ((p pos) (g groups) (f fk) (count ,count))
                   (,required p g
                              (lambda ()
                                (if (<= count 0)
                                    (f)
                                    (,mb p g f))))))))))

    ;; specialized scan-loop repetition for ($char c) / ($class cs)
    (define (emit-rep-scan sub min max greedy k)
      (let* ((test (if (eq? (car sub) '$char)
                       `(char=? ,(cadr sub) (string-ref text j))
                       `(,(class-pred (cadr sub)) (string-ref text j))))
             (run-end `(let scan ((j pos))
                         (if (and (< j len) ,test)
                             (scan (+ j 1))
                             j)))
             (loop-name (new-rep-loop!)))
        (if greedy
            `(lambda (pos groups fk)
               (let ((pend ,run-end))
                 (let ,loop-name ((q ,(if max `(min pend (+ pos ,max)) 'pend)))
                   (if (< q (+ pos ,min))
                       (fk)
                       (begin ,tick
                              (,k q groups (lambda () (,loop-name (- q 1)))))))))
            `(lambda (pos groups fk)
               (let ((pend ,run-end))
                 (let ,loop-name ((q (+ pos ,min))
                                  (qend ,(if max `(min pend (+ pos ,max)) 'pend)))
                   (if (> q qend)
                       (fk)
                       (begin ,tick
                              (,k q groups (lambda () (,loop-name (+ q 1) qend)))))))))))

    (define (emit-possessive-rep-scan rep k)
      (let* ((sub (cadr rep))
             (min (caddr rep))
             (max (cadddr rep))
             (test (if (eq? (car sub) '$char)
                       `(char=? ,(cadr sub) (string-ref text j))
                       `(,(class-pred (cadr sub)) (string-ref text j))))
             (run-end `(let scan ((j pos))
                         (if (and (< j len) ,test)
                             (scan (+ j 1))
                             j))))
        `(lambda (pos groups fk)
           (let ((pend ,run-end))
             (let ((q ,(if max `(min pend (+ pos ,max)) 'pend)))
               (if (< q (+ pos ,min))
                   (fk)
                   (begin ,tick (,k q groups fk))))))))

    ;; B2: scan-loop repetition for a fixed multi-char body STR
    (define (emit-rep-scan-str str min max greedy k)
      (let* ((n (string-length str))
             (unit `(let loop ((i 0))
                      (or (>= i ,n)
                          (and (char=? (string-ref text (+ j i))
                                       (string-ref ,str i))
                               (loop (+ i 1))))))
             (run-end `(let scan ((j pos))
                         (if (and (<= (+ j ,n) len) ,unit)
                             (scan (+ j ,n))
                             j)))
             (unit-min (* min n))
             (loop-name (new-rep-loop!)))
        (if greedy
            `(lambda (pos groups fk)
               (let ((pend ,run-end))
                 (let ,loop-name ((q ,(if max `(min pend (+ pos ,(* max n))) 'pend)))
                   (if (< q (+ pos ,unit-min))
                       (fk)
                       (,k q groups (lambda () (,loop-name (- q ,n))))))))
            `(lambda (pos groups fk)
               (let ((pend ,run-end))
                 (let ,loop-name ((q (+ pos ,unit-min))
                                  (qend ,(if max `(min pend (+ pos ,(* max n))) 'pend)))
                   (if (> q qend)
                       (fk)
                       (,k q groups (lambda () (,loop-name (+ q ,n) qend))))))))))

    (define (possessive-rep-follow? rep term)
      (let* ((sub (cadr rep))
             (greedy (car (cddddr rep)))
             (ts (fixed-string term)))
        (and ts
             (positive? (string-length ts))
             greedy
             (not (charset-contains?
                   (if (eq? (car sub) '$char)
                       (charset-of-char (cadr sub))
                       (cadr sub))
                   (string-ref ts 0))))))

    ;; C1: fuse char/class repetition followed by a literal terminator.
    ;; Enter the continuation only where the whole terminator matches.
    ;; When its first character is disjoint from the repeated set, greedy
    ;; repetition is possessive and needs no backtracking loop.
    (define (emit-rep-then-lit rep term k)
      (let* ((sub (cadr rep))
             (min (caddr rep))
             (max (cadddr rep))
             (greedy (car (cddddr rep)))
             (ts (fixed-string term))
             (tn (string-length ts))
             (possessive? (possessive-rep-follow? rep term))
             (test (if (eq? (car sub) '$char)
                       `(char=? ,(cadr sub) (string-ref text j))
                       `(,(class-pred (cadr sub)) (string-ref text j))))
             (run-end `(let scan ((j pos))
                         (if (and (< j len) ,test)
                             (scan (+ j 1))
                             j)))
             (term-test
              `(and (<= (+ q ,tn) len)
                    (let loop ((i 0))
                      (or (>= i ,tn)
                          (and (char=? (string-ref text (+ q i))
                                       (string-ref ,ts i))
                               (loop (+ i 1)))))))
             (tick tick)
             (loop-name (new-rep-loop!)))
        (cond
          (possessive?
           `(lambda (pos groups fk)
              (let ((pend ,run-end))
                (let ((q ,(if max `(min pend (+ pos ,max)) 'pend)))
                  (cond ((< q (+ pos ,min)) (fk))
                        (,term-test
                         (begin ,tick (,k (+ q ,tn) groups fk)))
                        (else (fk)))))))
          (greedy
           `(lambda (pos groups fk)
              (let ((pend ,run-end))
                (let ,loop-name ((q ,(if max `(min pend (+ pos ,max)) 'pend)))
                  (cond ((< q (+ pos ,min)) (fk))
                        (,term-test
                         (begin ,tick
                                (,k (+ q ,tn) groups
                                     (lambda () (,loop-name (- q 1))))))
                        (else (,loop-name (- q 1))))))))
          (else
           `(lambda (pos groups fk)
              (let ((pend ,run-end))
                (let ,loop-name ((q (+ pos ,min)))
                  (cond ((or (> q pend) ,(if max `(> q (+ pos ,max)) #f)) (fk))
                        (,term-test
                         (begin ,tick
                                (,k (+ q ,tn) groups
                                     (lambda () (,loop-name (+ q 1))))))
                        (else (,loop-name (+ q 1)))))))))))

    ;; can this seq element start a fused scan+terminator matcher?
    (define (rep-scannable? node)
      (and (eq? (car node) '$rep)
           (memq (caadr node) '($char $class))))

    (define (literal-node? node)
      (and (fixed-string node) #t))

    (define (emit-required-check required start)
      (let* ((n (string-length required))
             (c0 (string-ref required 0))
             (shifts (make-bmh-table required))
             (test-rest
              (lambda (pos)
                `(let loop ((i 1))
                   (or (>= i ,n)
                       (and (char=? (string-ref text (+ ,pos i))
                                    (string-ref ,required i))
                            (loop (+ i 1))))))))
        (if shifts
            (let ((last-c (string-ref required (- n 1))))
              `(let required-scan ((q (max 0 ,start)))
                 (let ((last (+ q ,(- n 1))))
                   (and (< last len)
                        (let* ((ci (char->integer (string-ref text last)))
                               (skip (if (< ci 256)
                                         (vector-ref (quote ,shifts) ci)
                                         ,n)))
                          (or (and (char=? (string-ref text last) ,last-c)
                                   (char=? (string-ref text q) ,c0)
                                   ,(test-rest 'q))
                              (required-scan (+ q skip))))))))
            `(let required-scan ((q (max 0 ,start)))
               (and (<= (+ q ,n) len)
                    (or (and (char=? (string-ref text q) ,c0)
                             ,(test-rest 'q))
                        (required-scan (+ q 1))))))))

    (define (emit-adaptive-first-set-search pred required try-expr)
      `(let search ((p (max 0 start0)) (misses 0))
         (cond ((> p len) #f)
               ((and (< p len) (,pred (string-ref text p)))
                (let ((r (,try-expr p)))
                  (cond (r r)
                        ((= misses ,(- adaptive-required-threshold 1))
                         (if ,(emit-required-check required 'p)
                             (search (+ p 1) ,adaptive-required-threshold)
                             #f))
                        (else (search (+ p 1) (+ misses 1))))))
               (else (search (+ p 1) misses)))))

    (define (emit-ci-prefix-search prefix try-expr)
      (let* ((plen (length prefix))
             (sets (list->vector prefix))
             (shifts (make-bmh-ci-table prefix))
             (failures (make-kmp-ci-table prefix))
             (first-pred (class-pred (car prefix)))
             (last-pred (class-pred (list-ref prefix (- plen 1))))
             (anchor-test
              (if (eq? anchor 'bol)
                  '(or (zero? q)
                       (char=? #\newline (string-ref text (- q 1))))
                  #t))
             (prefix-test
              (let check ((i 1))
                (if (= i plen)
                    #t
                    `(and (,(class-pred (list-ref prefix i))
                           (string-ref text (+ q ,i)))
                          ,(check (+ i 1))))))
             (scan-body
              (if shifts
                  `(let* ((c (string-ref text last))
                          (ci (char->integer c))
                          (skip (if (< ci 256)
                                    (vector-ref (quote ,shifts) ci)
                                    ,plen)))
                     (cond
                       ((not (and (,last-pred c)
                                  (,first-pred (string-ref text q))
                                  ,anchor-test))
                        (scan (+ q skip) work))
                       ((> (+ work ,plen) budget)
                        (search-prefix-ci-kmp
                         text q len (quote ,sets)
                         ,(if (eq? anchor 'bol) ''bol #f)
                         (quote ,failures) ,try-expr))
                       (,prefix-test
                        (let ((r (,try-expr q)))
                          (or r (scan (+ q skip) (+ work ,plen)))))
                       (else (scan (+ q skip) (+ work ,plen)))))
                  `(cond
                     ((not (and (,last-pred (string-ref text last))
                                (,first-pred (string-ref text q))
                                ,anchor-test))
                      (scan (+ q 1) work))
                     ((> (+ work ,plen) budget)
                      (search-prefix-ci-kmp
                       text q len (quote ,sets)
                       ,(if (eq? anchor 'bol) ''bol #f)
                       (quote ,failures) ,try-expr))
                     (,prefix-test
                      (let ((r (,try-expr q)))
                        (or r (scan (+ q 1) (+ work ,plen)))))
                     (else (scan (+ q 1) (+ work ,plen)))))))
        `(let ((budget (* 2 (max 0 (- len (max 0 start0))))))
           (let scan ((q (max 0 start0)) (work 0))
             (let ((last (+ q ,(- plen 1))))
               (if (>= last len)
                   #f
                   ,scan-body))))))

    (define (emit-try-result end)
      (if (eq? result-mode 'span)
          `(and ,end
                (begin
                  (vector-set! start-box 0 pos)
                  ,end))
          end))

    ;; -- assemble the searcher ----------------------------------------
    (let* ((m (emit-node ast accept))
           (ngc (* 2 ngroups))
           (fs (first-set ast))
           (try (cond
                  (full-result?
                   `(lambda (pos)
                      (vector-fill! gs -1)
                      (vector-set! gs 0 pos)
                      (let ((end (,m pos gs (lambda () #f))))
                        (and end
                             (cons end (%finalize gs end))))))
                  (capture-state?
                   `(lambda (pos)
                      (vector-fill! gs -1)
                      (let ((end (,m pos gs (lambda () #f))))
                        ,(emit-try-result 'end))))
                  (else
                   `(lambda (pos)
                      (let ((end (,m pos #f (lambda () #f))))
                        ,(emit-try-result 'end))))))
           (literal-try
            (let ((literal (fixed-string ast)))
              (and literal
                   (let ((n (string-length literal)))
                     `(lambda (pos)
                        ,(cond
                           (full-result?
                            `(let ((end (+ pos ,n)))
                               (vector-fill! gs -1)
                               (vector-set! gs 0 pos)
                               (cons end (%finalize gs end))))
                           ((eq? result-mode 'span)
                            `(begin
                               (vector-set! start-box 0 pos)
                               (+ pos ,n)))
                           (else `(+ pos ,n))))))))
           (search-try (or literal-try 'try))
           (search
            (cond
              (anchored?
               `(try (max 0 start0)))
              ((eq? anchor 'bos)
               `(if (<= start0 0) (try 0) #f))
              ((and (eq? anchor 'bol) (not prefix) (not ci-prefix))
               `(let search ((p (max 0 start0)))
                  (cond ((> p len) #f)
                        ((and (or (zero? p)
                                  (char=? #\newline (string-ref text (- p 1))))
                              (,search-try p)))
                        (else (search (+ p 1))))))
              ((and prefix (positive? (string-length prefix)))
               (let* ((plen (string-length prefix))
                      (c0 (string-ref prefix 0))
                      (shifts (make-bmh-table prefix))
                      (failures (and shifts (make-kmp-table prefix)))
                      (last-c (string-ref prefix (- plen 1))))
                 (if shifts
                     `(let ((budget (* 2 (max 0 (- len (max 0 start0))))))
                        (let scan ((q (max 0 start0)) (work 0))
                          (let ((last (+ q ,(- plen 1))))
                            (if (>= last len)
                                #f
                                (let* ((ci (char->integer (string-ref text last)))
                                       (skip (if (< ci 256)
                                                 (vector-ref (quote ,shifts) ci)
                                                 ,plen)))
                                  (cond
                                    ((not (and (char=? (string-ref text last) ,last-c)
                                               (char=? (string-ref text q) ,c0)
                                               ,(if (eq? anchor 'bol)
                                                    `(or (zero? q)
                                                         (char=? #\newline
                                                                 (string-ref text (- q 1))))
                                                    #t)))
                                     (scan (+ q skip) work))
                                    ((> (+ work ,plen) budget)
                                     (search-prefix-kmp
                                      text q len ,prefix
                                      ,(if (eq? anchor 'bol) ''bol #f)
                                      (quote ,failures) ,search-try))
                                    ((let loop ((i 1))
                                       (or (>= i ,plen)
                                           (and (char=? (string-ref text (+ q i))
                                                        (string-ref ,prefix i))
                                                (loop (+ i 1)))))
                                     (let ((r (,search-try q)))
                                       (or r (scan (+ q skip) (+ work ,plen)))))
                                    (else
                                     (scan (+ q skip) (+ work ,plen)))))))))
                     `(let scan ((q (max 0 start0)))
                        (cond ((>= q len) #f)
                              ((char=? (string-ref text q) ,c0)
                               (if (and ,(if (eq? anchor 'bol)
                                             `(or (zero? q)
                                                  (char=? #\newline
                                                          (string-ref text (- q 1))))
                                             #t)
                                        (<= (+ q ,plen) len)
                                        (let loop ((i 1))
                                          (or (>= i ,plen)
                                              (and (char=? (string-ref text (+ q i))
                                                           (string-ref ,prefix i))
                                                   (loop (+ i 1))))))
                                   (let ((r (,search-try q)))
                                     (or r (scan (+ q 1))))
                                   (scan (+ q 1))))
                              (else (scan (+ q 1))))))))
              ((and ci-prefix (pair? ci-prefix))
               (emit-ci-prefix-search ci-prefix search-try))
              ;; C1: skip positions whose first char cannot begin a match
              ((and fs (pair? fs) (not (nullable? ast)))
               (let ((p (class-pred fs)))
                 (if adaptive-required
                     (emit-adaptive-first-set-search
                      p adaptive-required search-try)
                     `(let search ((p (max 0 start0)))
                        (cond ((> p len) #f)
                              ((and (< p len)
                                    (,p (string-ref text p))
                                    (,search-try p)))
                              (else (search (+ p 1))))))))
              (else
               `(let search ((p (max 0 start0)))
                  (cond ((> p len) #f)
                        ((,search-try p))
                        (else (search (+ p 1))))))))
           (search
            (if (and required (not adaptive-required))
                `(if ,(emit-required-check required 'start0) ,search #f)
                search))
           (pred-defs (map (lambda (entry)
                             (class-pred-def (car entry) (cdr entry)))
                           (reverse class-env)))
           (control?
            (and (ast-any? (lambda (n)
                             (and (eq? (car n) '$verb)
                                  (memq (cadr n) '(commit skip))))
                           ast)
                 #t))
           (body
            `(letrec (,@pred-defs
                      ,@recursion-defs
                      ,@(if #t
                            `((log-capture!
                               (lambda (s0)
                                 (when (>= (+ log-head 3) (vector-length capture-log))
                                   (let ((new (make-vector (* 2 (vector-length capture-log)) -1)))
                                     (let loop ((i 0))
                                       (when (< i (vector-length capture-log))
                                         (vector-set! new i (vector-ref capture-log i))
                                         (loop (+ i 1))))
                                     (set! capture-log new)))
                                 (vector-set! capture-log log-head s0)
                                 (vector-set! capture-log (+ log-head 1)
                                              (vector-ref gs s0))
                                 (vector-set! capture-log (+ log-head 2)
                                              (vector-ref gs (+ s0 1)))
                                 (set! log-head (+ log-head 3))))
                              (%restore-capture-log
                               (lambda (old-head)
                                 (let loop ()
                                   (when (> log-head old-head)
                                     (let ((i (- log-head 3)))
                                       (vector-set! gs (vector-ref capture-log i)
                                                    (vector-ref capture-log (+ i 1)))
                                       (vector-set! gs (+ (vector-ref capture-log i) 1)
                                                    (vector-ref capture-log (+ i 2)))
                                       (set! log-head i)
                                       (loop)))))))
                            '())
                      (try ,try)
                      ,@(if full-result?
                            `((%finalize
                               (lambda (gs end)
                                 (vector-set! gs 1 end)
                                 ,(if external-state?
                                      (if (<= ngroups 4)
                                          `(vector
                                            ,@(let loop ((i 0) (out '()))
                                                (if (= i (* 2 ngroups))
                                                    (reverse out)
                                                    (loop (+ i 1)
                                                          (cons `(vector-ref gs ,i) out)))))
                                          `(let ((result (make-vector ,(* 2 ngroups) -1)))
                                             (let loop ((i 0))
                                               (when (< i ,(* 2 ngroups))
                                                 (vector-set! result i (vector-ref gs i))
                                                 (loop (+ i 1))))
                                             result))
                                      'gs))))
                            '()))
               ,search)))
      (let ((matcher
             `(lambda (text start0 ,@(if (eq? result-mode 'span) '(start-box) '()))
         (let ((len (string-length text))
               (steps 0)
               (capture-log ,(and (not external-state?) capture-logging?
                                  `(make-vector 16 -1)))
               (log-head 0)
               (atomic-depth 0)
               (active-calls ,(and (not external-state?)
                                   (eq? recursion-tracking 'groups)
                                   `(make-vector 8 0)))
               (active-depth 0)
               (commit-marker (and ,control? (list #f)))
               (skip-marker (and ,control? (list #f)))
               (gs ,(if external-state?
                        'gs
                        (if capture-state? `(make-vector ,ngc -1) #f))))
           ,(if control?
                `(let retry ()
                   (guard (e
                           ((and (pair? e) (eq? (car e) skip-marker))
                            (let ((next (cdr e)))
                              (set! start0
                                    (if (<= next start0) (+ start0 1) next))
                              (retry)))
                           ((eq? e commit-marker) #f)
                           (else (raise e)))
                     ,body))
                body)))))
       (if external-state?
           `(lambda (gs)
              (let ((capture-log ,(if capture-logging? `(make-vector 16 -1) #f))
                    (active-calls ,(if (eq? recursion-tracking 'groups)
                                       `(make-vector 8 0)
                                       #f)))
                ,matcher))
           matcher))))

)
;; ------------------------------------------------------------------
;; A2: replace / split code generation
;; ------------------------------------------------------------------

;; parse a replacement template at expansion time; returns a datum
;; expression (with `text` and `groups` in scope) producing the
;; substitution string.  Mirrors the public template syntax:
;; backslash-backslash, backslash-digit, backslash-k<name>
(define (template->datum tmpl names-alist . maybe-mask)
  (let ((n (string-length tmpl))
        (parts '()))
    (let loop ((i 0) (lit '()))
      (define (flush-lit!)
        (unless (null? lit)
          (set! parts (cons (list->string (reverse lit)) parts))))
      (cond
        ((>= i n)
         (flush-lit!)
         (if (null? parts) '"" (cons 'string-append (reverse parts))))
        ((char=? (string-ref tmpl i) (integer->char 92))
         (cond
           ((>= (+ i 1) n)
            (loop (+ i 1) (cons (integer->char 92) lit)))
           ((char=? (string-ref tmpl (+ i 1)) (integer->char 92))
            (flush-lit!)
            (set! parts (cons (string (integer->char 92)) parts))
            (loop (+ i 2) '()))
           ((char=? (string-ref tmpl (+ i 1)) #\k)
            (let ((j (and (< (+ i 3) n)
                          (string-index tmpl #\> (+ i 3)))))
              (if (not j)
                  (raise-regexp-parse-error "bad \\k<name> in template" tmpl)
                  (let* ((name (string->symbol (substring tmpl (+ i 3) j)))
                         (idx (cond ((assq name names-alist) => cdr)
                                    (else (raise-regexp-parse-error
                                           "unknown group in template" name)))))
                    (when (pair? maybe-mask)
                      (vector-set! (car maybe-mask) idx #t))
                    (flush-lit!)
                    (set! parts
                          (cons `(let ((start (vector-ref groups ,(* idx 2))))
                                   (if (>= start 0)
                                       (substring text start
                                                  (vector-ref groups ,(+ (* idx 2) 1)))
                                       (assertion-violation
                                        'rx-replace "group did not participate" ,idx)))
                                parts))
                    (loop (+ j 1) '())))))
           ((char-numeric? (string-ref tmpl (+ i 1)))
            (let ((idx (- (char->integer (string-ref tmpl (+ i 1))) 48)))
              (when (pair? maybe-mask)
                (vector-set! (car maybe-mask) idx #t))
              (flush-lit!)
              (set! parts
                    (cons `(let ((start (vector-ref groups ,(* idx 2))))
                             (if (>= start 0)
                                 (substring text start
                                            (vector-ref groups ,(+ (* idx 2) 1)))
                                 (assertion-violation
                                  'rx-replace "group did not participate" ,idx)))
                          parts))
              (loop (+ i 2) '())))
           (else
            (loop (+ i 1) (cons (string-ref tmpl i) lit)))))
        (else
         (loop (+ i 1) (cons (string-ref tmpl i) lit)))))))

(define (replacement-context ast ngroups names-alist template . external-state)
  (let* ((resolved (resolve-backrefs ast names-alist ngroups))
         (template-mask (make-vector ngroups #f))
         (subst (template->datum template names-alist template-mask))
         (full? (or (vector-ref template-mask 0)
                    (capture-mask-any? template-mask)))
         (capture-mask (merge-capture-masks!
                        (capture-usage-mask resolved ngroups)
                        template-mask))
         (external-state? (and (pair? external-state) (car external-state)))
         (searcher (cgen-make-searcher
                    resolved ngroups names-alist #f
                    (if full? 'full 'span)
                    capture-mask external-state?))
         (capture-state? (or full? (capture-mask-any? capture-mask))))
    (values searcher subst full? capture-state?)))

(define (replacement-bindings full? r subst)
  (if full?
      `((groups (cdr ,r))
        (ms (vector-ref groups 0))
        (me (car ,r))
        (subst (begin ,subst)))
      `((ms (vector-ref start-box 0))
        (me ,r)
        (subst (begin ,subst)))))

;; (lambda (text) ...) replacing the FIRST match with the template
(define (gen-replace pat-datum template)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (call-with-values
          (lambda () (replacement-context ast ngroups names-alist template))
        (lambda (searcher subst full? capture-state?)
          `(lambda (text)
             (let ((mm ,searcher)
                   ,@(if full? '() '((start-box (make-vector 1 0)))))
               (let ((r (mm text 0 ,@(if full? '() '(start-box)))))
                 (if (not r)
                     text
                     (let* ,(replacement-bindings full? 'r subst)
                       (string-append
                        (substring text 0 ms)
                        subst
                        (substring text me (string-length text)))))))))))))

;; (lambda (text) ...) replacing ALL matches with the template
(define (gen-replace-all pat-datum template)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (call-with-values
          (lambda () (replacement-context ast ngroups names-alist template #t))
        (lambda (searcher subst full? capture-state?)
          `(lambda (text)
             (let ((mm (,searcher
                        ,(if capture-state? `(make-vector ,(* 2 ngroups) -1) #f)))
                   (tlen (string-length text))
                   (out (open-output-string))
                   ,@(if full? '() '((start-box (make-vector 1 0)))))
               (let loop ((fstart 0) (from 0))
                 (let ((r (mm text from ,@(if full? '() '(start-box)))))
                   (if (not r)
                       (begin
                         (put-string out text fstart (- tlen fstart))
                         (get-output-string out))
                       (let* ,(replacement-bindings full? 'r subst)
                         (put-string out text fstart (- ms fstart))
                         (put-string out subst)
                         ,(if (nullable? ast)
                              '(if (= ms me)
                                   (loop ms (+ ms 1))
                                   (loop me me))
                              '(loop me me)))))))))))))

;; (lambda (text) ...) splitting on matches
(define (gen-split pat-datum)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (let* ((resolved (resolve-backrefs ast names-alist ngroups))
             (capture-state?
              (capture-mask-any? (capture-usage-mask resolved ngroups)))
             (searcher (cgen-make-searcher resolved ngroups names-alist #f 'span #f #t)))
        `(lambda (text)
           (let ((mm (,searcher
                      ,(if capture-state? `(make-vector ,(* 2 ngroups) -1) #f)))
                 (tlen (string-length text))
                 (start-box (make-vector 1 0)))
             (let loop ((fstart 0) (from 0) (acc '()))
               (let ((r (mm text from start-box)))
                 (cond
                   ((not r)
                    (reverse (cons (substring text fstart tlen) acc)))
                   (else
                    (let ((ms (vector-ref start-box 0))
                          (me r))
                      ,(if (nullable? ast)
                           '(loop me (if (= ms me) (+ me 1) me)
                                  (cons (substring text fstart ms) acc))
                           '(loop me me
                                  (cons (substring text fstart ms) acc))))))))))))))

;; -- expansion-time helpers for the static macros ------------------


(define (literal-pattern? datum)
  (or (string? datum) (symbol? datum) (char? datum) (pair? datum)))

;; unwrap one layer of (quote x)
(define (strip-quote datum)
  (if (and (pair? datum) (eq? (car datum) 'quote) (pair? (cdr datum)))
      (cadr datum)
      datum))

;; parse a literal pattern and return the generated searcher datum,
;; or #f when the pattern uses features codegen does not support
;; build a datum that evaluates to the names alist without quote

;; anchored variant: match must start exactly at the given position
(define (cgen-make-anchored ast ngroups names)
  (cgen-make-searcher ast ngroups names #t))


;; ------------------------------------------------------------------
;; C2: lexer support
;; ------------------------------------------------------------------

(define (ast-literal-string node)
  (case (car node)
    (($char) (string (cadr node)))
    (($lit) (cadr node))
    (($seq)
     (let loop ((nodes (cdr node)) (chars '()))
       (if (null? nodes)
           (list->string (reverse chars))
           (and (eq? (caar nodes) '$char)
                (loop (cdr nodes) (cons (cadar nodes) chars))))))
    (else #f)))

(define (literal-pattern-text pat)
  (call-with-values
      (lambda () (parse-string pat))
    (lambda (ast ngroups names-alist)
      (let ((literal (ast-literal-string ast)))
        (and literal (positive? (string-length literal)) literal)))))

(define (trie-insert! root literal index)
  (let loop ((node root) (i 0))
    (if (= i (string-length literal))
        (let ((old (vector-ref node 0)))
          (when (or (not old) (< index old))
            (vector-set! node 0 index)))
        (let* ((c (string-ref literal i))
               (child (cond ((assoc c (vector-ref node 1)) => cdr)
                            (else
                             (let ((new (vector #f '())))
                               (vector-set! node 1
                                            (cons (cons c new)
                                                  (vector-ref node 1)))
                               new)))))
          (loop child (+ i 1))))))

(define (lexer-trie-finish actions skips)
  `(if best
       (let ((lexeme (substring text pos best-end)))
         (cons (cond
                 ,@(map (lambda (action skip i)
                          `((= best ,i) ,(if skip ''%skip action)))
                        actions skips
                        (let loop ((i 0) (actions actions))
                          (if (null? actions)
                              '()
                              (cons i (loop (+ i 1) (cdr actions)))))))
               (cons lexeme best-end)))
       #f))

(define (emit-lexer-trie node pos-expr finish)
  (let* ((terminal (vector-ref node 0))
         (update (and terminal
                      `(or (not best) (< ,terminal best))))
         (body
          `(if (< ,pos-expr (string-length text))
               (let ((c (string-ref text ,pos-expr)))
                 (cond
                   ,@(map (lambda (entry)
                            `((char=? c ,(car entry))
                              ,(emit-lexer-trie
                                (cdr entry) `(+ ,pos-expr 1) finish)))
                          (vector-ref node 1))
                   (else ,finish)))
               ,finish)))
    (if terminal
        `(let ((best (if ,update ,terminal best))
               (best-end (if ,update ,pos-expr best-end)))
           ,body)
        body)))

(define (lexer-literal-group literals actions skips)
  (let ((root (vector #f '())))
    (let loop ((literals literals) (i 0))
      (when (pair? literals)
        (trie-insert! root (car literals) i)
        (loop (cdr literals) (+ i 1))))
    (values
     `(lambda (text pos)
        (let ((best #f)
              (best-end #f))
          ,(emit-lexer-trie root 'pos (lexer-trie-finish actions skips))))
     (charset-union*
      (map (lambda (literal) (charset-of-char (string-ref literal 0))) literals))
     #f)))

(define (lexer-rule-info pat action-datum skip?)
  (call-with-values
      (lambda () (parse-string pat))
    (lambda (ast ngroups names-alist)
      (let ((m (cgen-make-anchored ast ngroups names-alist)))
        (values `(lambda (text pos)
                   (let ((r (,m text pos)))
                     (and r
                          (let ((lexeme (substring text pos (car r))))
                            (cons ,(if skip? ''%skip action-datum)
                                  (cons lexeme (car r)))))))
                (first-set ast)
                (nullable? ast))))))

(define (make-lexer-dispatch first-sets nullables)
  (let ((dispatch (make-vector 256 0))
        (default-mask 0)
        (eof-mask 0))
    (let rules ((sets first-sets) (nullables nullables) (i 0))
      (if (null? sets)
          (values dispatch default-mask eof-mask)
          (let* ((fs (car sets))
                 (unknown (or (car nullables) (not fs)))
                 (bit (bitwise-arithmetic-shift-left 1 i)))
            (let ascii ((ci 0))
              (when (< ci 256)
                (when (or unknown
                          (charset-contains? fs (integer->char ci)))
                  (vector-set! dispatch ci
                               (bitwise-ior (vector-ref dispatch ci) bit)))
                (ascii (+ ci 1))))
            (when (or unknown
                      (exists (lambda (r) (>= (char->integer (cdr r)) 256)) fs))
              (set! default-mask (bitwise-ior default-mask bit)))
            (when unknown
              (set! eof-mask (bitwise-ior eof-mask bit)))
            (rules (cdr sets) (cdr nullables) (+ i 1)))))))

;; build one lexer rule's matcher datum: (text pos) -> (cons end groups) | #f
(define (lexer-rule-matcher pat)
  (call-with-values
      (lambda () (parse-string pat))
    (lambda (ast ngroups names-alist)
      (cgen-make-anchored ast ngroups names-alist))))

;; datum for one rule thunk: (text pos) -> (token-spec | #f)
;; token-spec = (cons action (cons lexeme end)); action may be the
;; symbol %skip to request skipping
(define (lexer-rule-thunk pat action-datum skip?)
  (let ((m (lexer-rule-matcher pat)))
    `(lambda (text pos)
       (let ((r (,m text pos)))
         (and r
              (let ((lexeme (substring text pos (car r))))
                (cons ,(if skip? ''%skip action-datum)
                      (cons lexeme (car r)))))))))


;; ------------------------------------------------------------------
;; D: quasiquote template expansion for the rx macro
;; ------------------------------------------------------------------

;; walk a quasiquote-template datum; (unquote d) -> d, splice lists
;; via (unquote-splicing d); nested quasiquote increments level.
(define (qq-walk tmpl level)
  (cond ((pair? tmpl)
         (cond ((and (eq? (car tmpl) 'unquote) (= level 0) (pair? (cdr tmpl)))
                (strip-quote (cadr tmpl)))
               ((and (eq? (car tmpl) 'quasiquote) (pair? (cdr tmpl)))
                (list 'quasiquote (qq-walk (cadr tmpl) (+ level 1))))
               ((and (eq? (car tmpl) 'unquote-splicing) (= level 0) (pair? (cdr tmpl)))
                (error 'rx "unquote-splicing not in list context" tmpl))
               (else
                (let loop ((items tmpl) (acc '()))
                  (cond ((null? items) (reverse acc))
                        ((and (pair? items)
                              (pair? (car items))
                              (eq? (caar items) 'unquote-splicing)
                              (= level 0))
                         (append (reverse acc)
                                 (strip-quote (cadr (car items)))
                                 (loop (cdr items) '())))
                        (else
                         (loop (cdr items) (cons (qq-walk (car items) level) acc))))))))
        (else tmpl)))

(define (rx-template->sre stx)
  (syntax-case stx (quasiquote)
    ((_ (quasiquote tmpl))
     (qq-walk (syntax->datum #'tmpl) 0))
    ((_ datum)
     (strip-quote (syntax->datum #'datum)))))

;; resolve (rx `tmpl) forms inside a pattern position before parsing
(define (normalize-pattern-datum d)
  (if (and (pair? d) (eq? (car d) 'rx) (pair? (cdr d)))
      (rx-template->sre (list 'dummy (cadr d)))
      d))

(define (gen-searcher pat-datum)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (values (cgen-make-searcher ast ngroups names-alist)
              (names->datum names-alist)))))

(define (gen-result-searcher pat-datum result-mode)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (or (and (eq? result-mode 'boolean)
               (not (catastrophe-free? ast))
               (dfa-make-searcher ast #t))
          (cgen-make-searcher ast ngroups names-alist #f result-mode)))))

(define (gen-boolean-searcher pat-datum)
  (gen-result-searcher pat-datum 'boolean))

(define (pattern-nullable? pat-datum)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist) (nullable? ast))))

(define (gen-span-searcher pat-datum)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (let* ((resolved (resolve-backrefs ast names-alist ngroups))
             (capture-state?
              (capture-mask-any? (capture-usage-mask resolved ngroups))))
        (values (cgen-make-searcher resolved ngroups names-alist #f 'span #f #t)
                ngroups
                capture-state?)))))

(define (gen-fold-searcher pat-datum kons-datum)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (let* ((span? (fold-match-unused? kons-datum))
             (capture-state?
              (if span?
                  (capture-mask-any?
                   (capture-usage-mask
                    (resolve-backrefs ast names-alist ngroups) ngroups))
                  #t)))
        (values (cgen-make-searcher ast ngroups names-alist #f
                                    (if span? 'span 'full) #f #t)
                (names->datum names-alist)
                span?
                ngroups
                capture-state?)))))

(define (gen-anchored-searcher pat-datum)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (values (cgen-make-searcher ast ngroups names-alist #t 'full)
              (names->datum names-alist)))))

(define (gen-anchored-boolean-searcher pat-datum)
  (call-with-values
      (lambda () (parse-literal-pattern (normalize-pattern-datum pat-datum)))
    (lambda (ast ngroups names-alist)
      (or (and (not (catastrophe-free? ast))
               (dfa-make-searcher ast #f))
          (cgen-make-searcher ast ngroups names-alist #t 'boolean)))))

(define (gen-regexp-object pat-datum)
  (let ((pattern (normalize-pattern-datum pat-datum)))
    (call-with-values
        (lambda () (parse-literal-pattern pattern))
      (lambda (ast ngroups names-alist)
        `(make-regexp-obj
          ,(if (or (pair? pattern) (symbol? pattern))
               `(quote ,pattern)
               pattern)
          ,ngroups
          ,(names->datum names-alist)
          ,(cgen-make-searcher ast ngroups names-alist))))))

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
                                    '(vector-ref groups 0)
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
          `(let ((mm (,(cgen-make-searcher ast ngroups names-alist #f 'full #f #t)
                      (make-vector ,(* 2 ngroups) -1))))
         (let loop ((from 0) (acc ,knil-datum))
           (let ((r (mm ,text-datum from)))
             (if (not r)
                 acc
                 (let* ((groups (cdr r))
                        (start (vector-ref groups 0))
                        (end (car r)))
                   (loop (if (= start end) (+ end 1) end)
                         (,kons-datum (make-match-obj ,text-datum start end
                                                      groups ',names-alist)
                                      acc)))))))))))

;; Datum protocol: matchers and success continuations are all
;;   (lambda (pos groups fk) ...)
;; i.e. CPS with the success continuation baked in, with `text` closed over.

)
