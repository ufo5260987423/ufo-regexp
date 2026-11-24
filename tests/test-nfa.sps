#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Differential tests for the optional capture-free Pike NFA.
;; SPDX-License-Identifier: MIT
#!r6rs

(import (rnrs (6)) (only (chezscheme) format) (srfi :64 testing) (ufo regexp))

(define (nfa-regexp pattern)
  (parameterize ((regexp-use-nfa #t))
    (regexp pattern)))

(define (span-at re text start)
  (let ((m (regexp-match re text start)))
    (and m (list (regexp-match-start m) (regexp-match-end m)))))

(define patterns
  '("" "a" "abc" "." "a.c" "日本" "[a-z]+" "[^a]+" "\\d+" "\\w+" "\\s"
    "a*" "a*?" "a+" "a+?" "a?" "a??" "a{2}" "a{2,4}" "a{2,4}?" "a{2,}"
    "(?:ab)+" "(?:ab)*?" "(?:a|b)+" "(?:a|aa)+" "(?:aa|a)+"
    "a|aa" "aa|a" "(?:a|ab)(?:c|bcd)" "(?:ab|a)b" "(?:a|ab)b"
    "(?:a*)*" "(?:a+)+" "(?:a+)+$" "(?:x+x+)+y"
    "(?:a?)*" "(?:a??)*" "(?:|a)*" "(?:a|)*" "(?:|a){2}"
    "(?:a|aa)*?a" "(?:a*)a" "(?:a*?)a" "(?:a{0,3})a"
    "^a" "a$" "^a*$" "\\Aabc" "abc\\z" "\\bword\\b" "\\Bword"
    "^[a-z]+$" "(?:[^\\n])*$"))

(define texts
  (list "" "a" "aa" "aaa" "aaaa" "b" "ab" "ba" "abc" "aaab" "abcd"
        "abab" "ababab" "aaac" "word word" "_word!" "日本abc" "xxy"
        "\naa\n" "aaaa\n" "a\nb" (make-string 10 #\a)
        (string-append (make-string 10 #\a) "b")))

(test-begin "ufo-regexp optional Pike NFA")

(for-each
 (lambda (pattern)
   (let ((default (regexp pattern))
         (nfa (nfa-regexp pattern)))
     (for-each
      (lambda (text)
        (let loop ((start 0))
          (when (<= start (string-length text))
            (test-equal (format "~s on ~s at ~s" pattern text start)
              (span-at default text start)
              (span-at nfa text start))
            (loop (+ start 1))))
        (test-equal (format "~s on ~s past end" pattern text)
          (span-at default text (+ (string-length text) 1))
          (span-at nfa text (+ (string-length text) 1))))
      texts)))
 patterns)

(test-equal "capturing groups use the backtracking fallback"
  '(0 4 "zaaa")
  (let ((m (regexp-match (nfa-regexp "([a-z]+)") "zaaa!")))
    (list (regexp-match-start m) (regexp-match-end m)
          (regexp-match-submatch m 1))))

(test-assert "backreferences use the backtracking fallback"
  (regexp-match? (nfa-regexp "(ab)\\1") "xxabab"))

(test-equal "positive lookahead keeps its capture in the fallback"
  "a"
  (regexp-match-submatch (regexp-match (nfa-regexp "(?=(a))a") "a") 1))

(test-assert "negative lookahead uses the backtracking fallback"
  (regexp-match? (nfa-regexp "a(?!b)") "ac"))

(test-equal "required-string precheck runs before the NFA"
  #f
  (parameterize ((regexp-backtrack-limit 1))
    (regexp-match? (nfa-regexp "(?:x+x+)+needle") "xxxxneedl")))

(test-assert "nested repetitions stay practical on a long failure"
  (let ((re (nfa-regexp "(?:a+)+$")))
    (parameterize ((regexp-backtrack-limit #f))
      (not (regexp-match? re (string-append (make-string 4000 #\a) "b"))))))

(let ((runner-fail-count (test-runner-fail-count (test-runner-get))))
  (test-end)
  (exit (if (zero? runner-fail-count) 0 1)))
