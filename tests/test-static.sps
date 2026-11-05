#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Equivalence tests: rx-match / rx-match? / rx-fold (compile-time
;; codegen) must agree with regexp-match / regexp-match? / regexp-fold
;; (runtime engine) on every case.
;; SPDX-License-Identifier: MIT
#!r6rs

(import (rnrs (6)) (srfi :64 testing) (ufo regexp) (ufo regexp static) (ufo regexp lexer))

(test-begin "ufo-regexp static (compile-time codegen)")

;; (pattern text [start]) cases covering the whole feature matrix
(define cases
  '(("abc" "abc")
    ("abc" "xabcx")
    ("abc" "abd")
    ("a.c" "abc")
    ("a.c" "a\nc")
    ("cat|dog" "hotdog")
    ("cat|dog" "cow")
    ("a|" "")
    ("a|" "a")
    ("^abc" "abcdef")
    ("^bc" "abc")
    ("def$" "abcdef")
    ("^$" "")
    ("^b" "a\nb")
    ("b$" "a\nb\nc")
    ("\\bfoo" "a foo")
    ("\\bfoo" "afood")
    ("foo\\b" "foo bar")
    ("\\Bfoo" "afood")
    ("ab*c" "ac")
    ("ab*c" "abbbbc")
    ("ab+c" "abbc")
    ("ab+c" "ac")
    ("ab?c" "abc")
    ("ab?c" "ac")
    ("a{2}" "aaaa")
    ("^a{3}$" "aa")
    ("^a{2,}$" "aaaa")
    ("^a{2,3}$" "aaa")
    ("^a{2,3}$" "aaaa")
    ("a(.*?)c" "abcabc")
    ("a(.*?)c" "ac")
    ("a(b+)c" "abbbc")
    ("(a)(b)" "ab")
    ("((a)(b))" "ab")
    ("(a)?b" "b")
    ("(a|b)c" "bc")
    ("(a|ab)(c|bcd)$" "abcd")
    ("^(a|ab)(c|bcd)(d?)$" "abcd")
    ("(a+)\\1" "aa")
    ("(\\w+) \\1" "foo foo")
    ("(a)\\1" "ab")
    ("(a+)(a*)" "aaa")
    ("(a+)(a+)c" "aaac")
    ("a(?=b)" "ab")
    ("a(?=b)" "ac")
    ("a(?!b)" "ac")
    ("a(?!b)" "ab")
    ("(?=a+)a*b" "aab")
    ("\\w+(?!\\s)" "hello!")
    ("[abc]+" "cab")
    ("[a-c]+" "abcab")
    ("[^abc]+" "xyz")
    ("[\\d]+" "abc123")
    ("[a\\s]+" "b a c")
    ("a\\nb" "a\nb")
    ("\\x41B" "AB")
    ("a\\.b" "a.b")
    ("[a-z]+([0-9]+)" "abx987")
    ("(?<w>\\w+)" "foo")
    ("(?<w>\\w+)\\s+\\k<w>" "foo foo")
    ("(a)?b" "ab")
    ("a|b|c" "xxbxx")
    ("(?:ab)+c" "ababc")
    ("a()*c" "ac")
    ("\\d{3}-\\d{4}" "555-1234")
    ("(x+x+)+y" "xxxxxxxxxxxxxxxxxxxxxxxy")
    ;; SRE literal patterns (compile-time)
    ((: "a" (+ "b") "c") "abbbc")
    ((+ numeric) "x123")
    ((: (+ (char-range #\a #\c))) "abcc")
    ((: bos "a" eos) "a")
    ((: "a" (look "b")) "ab")
    ((: "a" (neg-look "b")) "ac")
    ((group g "a") "a")
    ((: (* "a") "b") "aab")
    ((: (= 2 "a") "b") "aab")
    ((: (** 1 3 "a") "b") "aaab")))

(define (check-equivalence pat text)
  (let ((name (call-with-string-output-port
                (lambda (p) (write pat p) (write " on " p) (write text p)))))
    ;; match?
    (test-equal (string-append name " [match?]")
      (regexp-match? pat text)
      (rx-match? pat text))
    ;; match details
    (let ((a (regexp-match pat text))
          (b (rx-match pat text)))
      (test-equal (string-append name " [matched]")
        (and a #t) (and b #t))
      (when (and a b)
        (test-equal (string-append name " [start/end]")
          (list (regexp-match-start a) (regexp-match-end a))
          (list (regexp-match-start b) (regexp-match-end b)))
        (let ((n (regexp-match-count a)))
          (test-equal (string-append name " [count]") n (regexp-match-count b))
          (let loop ((i 0))
            (when (< i n)
              (test-equal (string-append name " [group " (number->string i) "]")
                (regexp-match-submatch a i)
                (regexp-match-submatch b i))
              (loop (+ i 1)))))))
    ;; fold
    (test-equal (string-append name " [fold]")
      (regexp-fold pat (lambda (m acc) (+ acc 1)) 0 text)
      (rx-fold pat (lambda (m acc) (+ acc 1)) 0 text))))

(for-each (lambda (c) (check-equivalence (car c) (cadr c))) cases)

;; start-offset argument
(test-equal "rx-match with start"
  "a"
  (regexp-match-submatch (rx-match "a" "abca" 2)))
(test-equal "regexp-match with start (same)"
  "a"
  (regexp-match-submatch (regexp-match "a" "abca" 2)))

;; backtrack limit applies to generated code too
(test-assert "macro backtrack limit"
  (guard (e ((regexp-backtrack-limit? e) #t) (else #f))
    (parameterize ((regexp-backtrack-limit 100))
      (rx-match? "(a+)+$" (make-string 30 #\a)))))

;; replace / replace-all / split equivalence (macro vs runtime)
(define replace-cases
  '(("b+" "abbbc" "X")
    ("(\\w+)@(\\w+)" "a@b c@d" "\\2.\\1")
    ("a" "aba" "[\\0]")
    ("" "ab" "|")
    ("(?<x>foo)(?<y>bar)" "foobar" "\\k<y>\\k<x>")
    ("(a)(b)" "ab" "\\2\\1")
    ("z" "abc" "Q")
    ("\\d+" "a1b22" "#")))

(for-each
 (lambda (c)
   (let ((pat (list-ref c 0))
         (text (list-ref c 1))
         (subst (list-ref c 2)))
     (test-equal "replace macro == runtime"
       (regexp-replace pat text subst)
       (rx-replace pat text subst))
     (test-equal "replace-all macro == runtime"
       (regexp-replace-all pat text subst)
       (rx-replace-all pat text subst))))
 replace-cases)

(test-equal "split macro 1" (regexp-split "," "a,b,,c") (rx-split "," "a,b,,c"))
(test-equal "split macro 2" (regexp-split "\\s+" " a  b ") (rx-split "\\s+" " a  b "))
(test-equal "split macro 3" (regexp-split "z" "abc") (rx-split "z" "abc"))

;; define-rx / lexer / rx composition
(test-equal "define-rx searcher"
  '(7 . #((5 . 7) #f))
  (let ()
    (define-rx digits "\\d+")
    (digits "call 12-34 now" 0)))

(test-assert "lexer tokens"
  (let ()
    (define-lexer next-token
      (("\\s+") 'skip)
      (("[0-9]+") (string->number lexeme))
      (("[a-zA-Z_][a-zA-Z0-9_]*") (string->symbol lexeme))
      (("=") 'eq))
    (and (call-with-values
             (lambda () (next-token "foo = 42" 0))
           (lambda (t l p) (and (eq? t 'foo) (equal? l "foo") (= p 3))))
         (call-with-values
             (lambda () (next-token "foo = 42" 4))
           (lambda (t l p) (and (eq? t 'eq) (= p 5))))
         (call-with-values
             (lambda () (next-token "foo = 42" 6))
           (lambda (t l p) (and (= t 42) (= p 8))))
         (not (next-token "???" 0)))))

(test-equal "rx quasiquote composition"
  #t
  (rx-match? (rx `(: ,'(: "user" "-") (+ numeric))) "user-1234"))

;; variable patterns fall back to the runtime engine and agree
(let ((pat "(a+)(b*)")
      (text "xxaaabby"))
  (test-equal "fallback match?"
    (regexp-match? pat text)
    (rx-match? pat text))
  (test-equal "fallback fold"
    (regexp-fold pat (lambda (m n) (+ n 1)) 0 text)
    (rx-fold pat (lambda (m n) (+ n 1)) 0 text)))

(let ((runner-fail-count (test-runner-fail-count (test-runner-get))))
  (test-end)
  (exit (if (zero? runner-fail-count) 0 1)))
