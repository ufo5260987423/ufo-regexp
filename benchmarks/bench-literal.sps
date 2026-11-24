#!/usr/bin/env scheme-script
#!r6rs
(import (rnrs (6)) (only (chezscheme) cpu-time) (ufo regexp static))

(define (now) (/ (cpu-time) 1000.0))
(define (bench name thunk)
  (thunk)
  (let* ((reps 300) (t0 (now)))
    (let loop ((i reps)) (unless (zero? i) (thunk) (loop (- i 1))))
    (display name) (display "\t") (write (/ (- (now) t0) reps)) (newline)))

(define (naive text needle)
  (let ((n (string-length needle))
        (len (string-length text))
        (c0 (string-ref needle 0)))
    (let scan ((q 0))
      (cond ((> (+ q n) len) #f)
            ((char=? (string-ref text q) c0)
             (or (let loop ((i 1))
                   (or (>= i n)
                       (and (char=? (string-ref text (+ q i))
                                    (string-ref needle i))
                            (loop (+ i 1)))))
                 (scan (+ q 1))))
            (else (scan (+ q 1)))))))

(define haystack
  (string-append (make-string 50000 #\x) "needle" (make-string 50000 #\x)))
(define long-haystack
  (string-append (make-string 50000 #\x) "abcdefghijklmnop" (make-string 50000 #\x)))
(define no-match (make-string 100000 #\x))
(define repetitive-haystack
  (string-append (make-string 50000 #\a) "aaaaab" (make-string 50000 #\a)))
(define periodic-haystack (make-string 100000 #\a))

(bench "runtime needle" (lambda () (regexp-match? "needle" haystack)))
(bench "macro needle" (lambda () (rx-match? "needle" haystack)))
(bench "naive needle" (lambda () (naive haystack "needle")))
(bench "runtime long" (lambda () (regexp-match? "abcdefghijklmnop" long-haystack)))
(bench "macro long" (lambda () (rx-match? "abcdefghijklmnop" long-haystack)))
(bench "naive long" (lambda () (naive long-haystack "abcdefghijklmnop")))
(bench "runtime no-match" (lambda () (regexp-match? "needle" no-match)))
(bench "macro no-match" (lambda () (rx-match? "needle" no-match)))
(bench "naive no-match" (lambda () (naive no-match "needle")))
(bench "runtime repetitive" (lambda () (regexp-match? "aaaaab" repetitive-haystack)))
(bench "macro repetitive" (lambda () (rx-match? "aaaaab" repetitive-haystack)))
(bench "naive repetitive" (lambda () (naive repetitive-haystack "aaaaab")))
(bench "runtime periodic" (lambda () (regexp-match? "aaaaaaaabaaaaaaaa" periodic-haystack)))
(bench "macro periodic" (lambda () (rx-match? "aaaaaaaabaaaaaaaa" periodic-haystack)))
