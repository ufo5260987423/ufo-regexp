;; -*- mode: scheme; coding: utf-8 -*-
;; Ordered Pike NFA for the capture-free regexp subset.
;; SPDX-License-Identifier: MIT
#!r6rs

(library (ufo regexp nfa)
  (export nfa-program? compile-nfa nfa-search)
  (import (rnrs (6)) (ufo regexp ast))

  (define-record-type nfa-program
    (fields code size entry))

  (define (compile-nfa ast)
    (let ((code (make-vector 32 #f))
          (size 0))

      (define (emit instruction)
        (when (= size (vector-length code))
          (let ((larger (make-vector (* 2 size) #f)))
            (let copy ((i 0))
              (when (< i size)
                (vector-set! larger i (vector-ref code i))
                (copy (+ i 1))))
            (set! code larger)))
        (let ((pc size))
          (vector-set! code pc instruction)
          (set! size (+ size 1))
          pc))

      (define (compile-sequence nodes next)
        (let loop ((nodes (reverse nodes)) (next next))
          (if (null? nodes)
              next
              (loop (cdr nodes) (compile-node (car nodes) next)))))

      (define (compile-alternation nodes next)
        (let ((entries (map (lambda (node) (compile-node node next)) nodes)))
          (let ((ordered (reverse entries)))
            (let loop ((nodes (cdr ordered)) (chain (car ordered)))
              (if (null? nodes)
                  chain
                  (loop (cdr nodes)
                        (emit (list 'split (car nodes) chain))))))))

      (define (compile-required count node next)
        (let loop ((count count) (next next))
          (if (zero? count)
              next
              (loop (- count 1) (compile-node node next)))))

      (define (compile-star node next greedy)
        (let* ((split (emit #f))
               (body (compile-node node split)))
          (vector-set! code split (list 'loop body next greedy))
          split))

      (define (compile-optional count node next greedy)
        (let loop ((count count) (next next))
          (if (zero? count)
              next
              (let* ((split (emit #f))
                     (body (compile-node node next)))
                (vector-set! code split
                             (if greedy
                                 (list 'split body next)
                                 (list 'split next body)))
                (loop (- count 1) split)))))

      (define (compile-repetition node next)
        (let ((sub (cadr node))
              (min (caddr node))
              (max (cadddr node))
              (greedy (car (cddddr node))))
          (let ((tail (if max
                          (compile-optional (- max min) sub next greedy)
                          (compile-star sub next greedy))))
            (compile-required min sub tail))))

      (define (compile-node node next)
        (case (car node)
          (($epsilon) next)
          (($char) (emit (list 'char (cadr node) next)))
          (($any) (emit (list 'any next)))
          (($class) (emit (list 'class (cadr node) next)))
          (($anchor) (emit (list 'anchor (cadr node) next)))
          (($seq) (compile-sequence (cdr node) next))
          (($alt) (compile-alternation (cdr node) next))
          (($rep) (compile-repetition node next))
          (else
           (assertion-violation 'compile-nfa "unsupported AST node" node))))

      (let* ((match (emit '(match)))
             (entry (compile-node ast match)))
        (make-nfa-program code size entry))))

  (define (anchor-matches? kind text pos)
    (case kind
      ((bol)
       (or (zero? pos)
           (char=? #\newline (string-ref text (- pos 1)))))
      ((eol)
       (or (= pos (string-length text))
           (char=? #\newline (string-ref text pos))))
      ((bos) (zero? pos))
      ((eos) (= pos (string-length text)))
      ((wb)
       (let ((before (and (> pos 0)
                          (word-char? (string-ref text (- pos 1)))))
             (after (and (< pos (string-length text))
                         (word-char? (string-ref text pos)))))
         (not (eq? (and before #t) (and after #t)))))
      ((nwb)
       (let ((before (and (> pos 0)
                          (word-char? (string-ref text (- pos 1)))))
             (after (and (< pos (string-length text))
                         (word-char? (string-ref text pos)))))
         (eq? (and before #t) (and after #t))))
      (else
       (assertion-violation 'nfa-search "unknown anchor" kind))))

  (define (closure-reversed code size seen starts pc start text pos)
    (let loop ((pending (list pc)) (acc '()))
      (if (null? pending)
          acc
          (let* ((pc (car pending))
                 (rest (cdr pending))
                 (instruction (vector-ref code pc)))
            (cond
              ((and (vector-ref seen pc) (eq? (car instruction) 'loop))
               (loop (cons (caddr instruction) rest) acc))
              ((vector-ref seen pc)
               (loop rest acc))
              (else
               (vector-set! seen pc #t)
               (vector-set! starts pc start)
               (case (car instruction)
                 ((char class any match)
                  (loop rest (cons pc acc)))
                 ((jump)
                  (loop (cons (cadr instruction) rest) acc))
                 ((split)
                  (loop (cons (cadr instruction)
                              (cons (caddr instruction) rest))
                        acc))
                 ((loop)
                  (if (cadddr instruction)
                      (loop (cons (cadr instruction)
                                  (cons (caddr instruction) rest))
                            acc)
                      (loop (cons (caddr instruction)
                                  (cons (cadr instruction) rest))
                            acc)))
                 ((anchor)
                  (if (anchor-matches? (cadr instruction) text pos)
                      (loop (cons (caddr instruction) rest) acc)
                      (loop rest acc)))
                 (else
                  (assertion-violation
                   'nfa-search "invalid NFA instruction" instruction)))))))))

  (define (nfa-result span ngroups)
    (let ((groups (make-vector ngroups #f)))
      (vector-set! groups 0 span)
      (cons (cdr span) groups)))

  (define (instruction-matches? instruction text pos tick)
    (and (< pos (string-length text))
         (begin
           (tick)
           (let ((c (string-ref text pos)))
             (case (car instruction)
               ((char) (char=? c (cadr instruction)))
               ((class) (charset-contains? (cadr instruction) c))
               ((any) (not (char=? c #\newline)))
               (else #f))))))

  (define (nfa-search program text start ngroups tick)
    (let* ((code (nfa-program-code program))
           (size (nfa-program-size program))
           (entry (nfa-program-entry program))
           (len (string-length text)))
      (let position ((pos start)
                     (current '())
                     (current-seen (make-vector size #f))
                     (current-starts (make-vector size #f))
                     (fallback #f))
        (if (and (null? current) fallback)
            (nfa-result fallback ngroups)
            (let* ((seen (if (null? current)
                             (make-vector size #f)
                             current-seen))
                   (starts (if (null? current)
                               (make-vector size #f)
                               current-starts))
                   (added (if fallback
                              '()
                              (closure-reversed
                               code size seen starts entry pos text pos)))
                   (threads (if fallback
                                current
                                (append current (reverse added))))
                   (next-seen (make-vector size #f))
                   (next-starts (make-vector size #f)))
              (let step ((remaining threads) (next-reversed '()))
                (cond
                  ((null? remaining)
                   (cond
                     ((pair? next-reversed)
                      (position (+ pos 1) (reverse next-reversed)
                                next-seen next-starts fallback))
                     (fallback (nfa-result fallback ngroups))
                     ((>= pos len) #f)
                     (else
                      (position (+ pos 1) '() next-seen next-starts #f))))
                  (else
                   (let* ((pc (car remaining))
                          (instruction (vector-ref code pc)))
                     (if (eq? (car instruction) 'match)
                         (let ((span (cons (vector-ref starts pc) pos)))
                           (if (null? next-reversed)
                               (nfa-result span ngroups)
                               (position (+ pos 1) (reverse next-reversed)
                                         next-seen next-starts span)))
                         (if (instruction-matches? instruction text pos tick)
                             (let ((added (closure-reversed
                                           code size next-seen next-starts
                                           (if (eq? (car instruction) 'any)
                                               (cadr instruction)
                                               (caddr instruction))
                                           (vector-ref starts pc)
                                           text (+ pos 1))))
                               (step (cdr remaining)
                                     (append added next-reversed)))
                             (step (cdr remaining) next-reversed))))))))))))

)
