#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Equivalence tests for the public and rx macro APIs on literal patterns.
;; SPDX-License-Identifier: MIT
#!r6rs

(import (rnrs (6)) (only (chezscheme) format) (srfi :64 testing) (ufo regexp) (ufo regexp static) (ufo regexp lexer))

(test-begin "ufo-regexp static (compile-time codegen)")

;; check-one: pattern is a macro-visible literal so codegen actually
;; runs; quoted in expression positions (SRE patterns are lists)
(define-syntax check-one
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       #'(let ((tag (format #f "~s on ~s" 'pat 'text)))
           (let ((a (regexp-match 'pat 'text))
                 (b (rx-match 'pat 'text)))
             (test-equal (string-append "match? " tag)
               (and a #t) (and b #t))
             (when (and a b)
               (test-equal (string-append "spans " tag)
                 (list (regexp-match-start a) (regexp-match-end a))
                 (list (regexp-match-start b) (regexp-match-end b)))
               (let ((n (regexp-match-count a)))
                 (test-equal (string-append "count " tag) n (regexp-match-count b))
                 (let loop ((i 0))
                   (when (< i n)
                     (test-equal (format #f "group ~a ~a" i tag)
                       (regexp-match-submatch a i)
                       (regexp-match-submatch b i))
                     (loop (+ i 1))))))
             (test-equal (string-append "fold " tag)
               (regexp-fold 'pat (lambda (m acc) (+ acc 1)) 0 'text)
               (rx-fold 'pat (lambda (m acc) (+ acc 1)) 0 'text))
             (test-equal (string-append "replace-all " tag)
               (regexp-replace-all 'pat 'text "X")
               (rx-replace-all 'pat 'text "X"))))))))

(define-syntax check-all
  (lambda (stx)
    (syntax-case stx ()
      ((_ (pat text) ...)
       #'(begin (check-one pat text) ...)))))

(check-all
  ("abc" "abc")
  ("abc" "xabcx")
  ("abc" "abd")
  ("abab" "aababaabab")
  ("aaaa" "aaaaaaaa")
  ("needle" "xxneedleneedle")
  ("日本世界" "日日本世界")
  ("🙂abc" "x🙂ab🙂abc")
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
  ("^0{1,2}?" "ac\n01 1a")
  ("(?:ab){1,2}?" "abab")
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
  ("(a{0,2})?\\1" "_2")
  ("(?<g4>(?:\\D|b))?\\k<g4>c??" "abab")
  ("(a+)(a*)" "aaa")
  ("(a+)(a+)c" "aaac")
  ("a(?=b)" "ab")
  ("a(?=b)" "ac")
  ("a(?!b)" "ac")
  ("a(?!b)" "ab")
  ("(?=a+)a*b" "aab")
  ("\\w+(?!\\s)" "hello!")
  ("[a-z]+[0-9]" "abc1")
  ("[a-z]+[a-z]" "aaaa")
  ("[a-z]+ab" "aaab")
  ("[a-z]+?ab" "aaab")
  ("[a-z]{1,2}ab" "aaaab")
  ("[a-z]+\\.com" "abc.com")
  ("[a-z]+\\.com" "abc.con")
  ("[a-z]+@[a-z]+\\.com" "user@example.com")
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
  ("(?:.|[a-c])" "a")
  ("(?:ab)+c" "ababc")
  ("a()*c" "ac")
  ("\\d{3}-\\d{4}" "555-1234")
  ((: "a" (+ "b") "c") "abbbc")
  ((+ numeric) "x123")
  ((: (+ (char-range #\a #\c))) "abcc")
  ((: bos "a" eos) "a")
  ((: "a" (look "b")) "ab")
  ((: "a" (neg-look "b")) "ac")
  ((group g "a") "a")
  ((: (* "a") "b") "aab")
  ((: (= 2 "a") "b") "aab")
  ((: (** 1 3 "a") "b") "aaab"))


;; start-offset argument
(test-equal "rx-match with start"
  "a"
  (regexp-match-submatch (rx-match "a" "abca" 2)))
(test-equal "regexp-match with start (same)"
  "a"
  (regexp-match-submatch (regexp-match "a" "abca" 2)))

(define (match-span m)
  (and m (list (regexp-match-start m) (regexp-match-end m))))

(define-syntax check-offsets
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text (start ...))
       #'(for-each
          (lambda (offset)
            (let ((a (regexp-match pat text offset))
                  (b (rx-match pat text offset)))
              (test-equal (format #f "offset ~s on ~s at ~s"
                                  'pat 'text offset)
                (match-span a) (match-span b))))
          (list start ...))))))

(check-offsets "a" "abca" (-1 0 1 2 4 5))
(check-offsets "" "ab" (0 1 2 3))
(check-offsets "^b" "a\nb" (0 1 2 3))
(check-offsets "\\Aabc" "abcabc" (0 1 3))
(check-offsets "(a)?\\1" "b" (0 1 2))
(check-offsets "(x+x+)+y" "yxxxxz" (0 1))
(check-offsets "needle" "xxneedleneedle" (0 1 3 8))
(check-offsets "🙂" "a🙂b🙂" (0 1 2 3 4))

(let ((text (string-append (make-string 100 #\a) "abcaa")))
  (test-equal "macro periodic literal fallback finds match"
    '(100 105)
    (let ((m (rx-match "abcaa" text)))
      (list (regexp-match-start m) (regexp-match-end m))))
  (test-equal "macro periodic literal fallback honors start offset"
    '(100 105)
    (let ((m (rx-match "abcaa" text 40)))
      (list (regexp-match-start m) (regexp-match-end m))))
  (test-assert "macro periodic literal fallback rejects missing match"
    (not (rx-match? "abcaa" (make-string 100 #\a)))))

;; backtrack limit applies to generated code too
(test-assert "macro backtrack limit"
  (guard (e ((regexp-backtrack-limit? e) #t) (else #f))
    (parameterize ((regexp-backtrack-limit 100))
      (rx-match? "(a+)+$" (make-string 30 #\a)))))

(test-equal "macro required character fails before backtracking"
  #f
  (parameterize ((regexp-backtrack-limit 1))
    (rx-match? "(x+x+)+y" "xxxxz")))

(test-equal "macro missing required string fails before backtracking"
  #f
  (parameterize ((regexp-backtrack-limit 1))
    (rx-match? "(x+x+)+needle" "xxxxneedl")))

(test-equal "macro shared alternation requirement fails before backtracking"
  #f
  (parameterize ((regexp-backtrack-limit 1))
    (rx-match? "(?:(x+x+)+needle|z+needle)" "zzzneedl")))

(let ((misses (apply string-append (make-list 40 "a0c"))))
  (test-assert "macro adaptive required string rejects absent suffix"
    (not (rx-match? "a+[0-9]+b" misses)))
  (test-equal "macro adaptive required string resumes after a successful check"
    '(120 123)
    (let ((m (rx-match "a+[0-9]+b" (string-append misses "a0b"))))
      (list (regexp-match-start m) (regexp-match-end m))))
  (test-assert "public adaptive required string rejects absent suffix"
    (not (regexp-match? "a+[0-9]+b" misses))))

(test-equal "rx-fold unused match preserves backreferences" 2
  (rx-fold "(a)\\1" (lambda (m n) (+ n 1)) 0 "aa aa"))
(test-equal "rx-fold unused match counts empty matches" 3
  (rx-fold "" (lambda (m n) (+ n 1)) 0 "ab"))
(test-equal "rx-fold nullable zero-width repetition advances" 3
  (rx-fold "(?:(?![ab]))+" (lambda (m n) (+ n 1)) 0 "2_"))
(test-equal "rx replace-all nullable zero-width repetition advances" "X2X_X"
  (rx-replace-all "(?:(?![ab]))+" "2_" "X"))
(test-equal "rx split nullable zero-width repetition advances" '("" "2" "_" "")
  (rx-split "(?:(?![ab]))+" "2_"))

(test-equal "cross-group possessive repetition preserves captures"
  '("user" "example")
  (let ((m (rx-match "^([a-z]+)@([a-z]+)\\.com$" "user@example.com")))
    (list (regexp-match-submatch m 1) (regexp-match-submatch m 2))))
(test-equal "cross-group possessive repetition preserves backreferences"
  "abc"
  (let ((m (rx-match "^([a-z]+)@\\1$" "abc@abc")))
    (regexp-match-submatch m 1)))
(test-equal "cross-group possessive repetition restores captures on failure"
  '(#f "abc")
  (let ((m (rx-match "^(?:([a-z]+)@x|([a-z]+)@y)$" "abc@y")))
    (list (regexp-match-submatch m 1) (regexp-match-submatch m 2))))

(test-assert "bounded possessive quantifier cuts repetition backtracking"
  (not (rx-match? "^a{1,2}+a$" "aa")))
(test-assert "bounded greedy quantifier retains repetition backtracking"
  (rx-match? "^a{1,2}a$" "aa"))
(test-assert "SRE atomic form" (rx-match? '(atomic "a") "a"))
(test-assert "rx atomic failure restores captures"
  (not (let ((m (rx-match "^(?:(?>a(b))c|ab)$" "ab")))
         (regexp-match-submatch m 1))))
(test-assert "rx nested atomic failure restores all captures"
  (not (let ((m (rx-match "^(?:(?>a(?>b(c))d|ab))e$" "abe")))
         (regexp-match-submatch m 1))))
(test-assert "rx capture undo log grows"
  (rx-match? "^(?>a(b)(c)(d)(e)(f)(g)(h))\\6\\5\\4\\3\\2\\1$"
             "abcdefghgfedcb"))

(test-equal "rx positive lookbehind span and capture" '(3 4 "b")
  (let ((m (rx-match "(?<=a(b))c" "zabc")))
    (list (regexp-match-start m) (regexp-match-end m)
          (regexp-match-submatch m 1))))
(test-assert "rx negative lookbehind rejects match"
  (not (rx-match? "(?<!ab)c" "abc")))
(test-assert "rx negative lookbehind accepts other prefix"
  (rx-match? "(?<!ab)c" "zac"))
(test-assert "rx anchored lookbehind" (rx-prefix-match? "(?<=a)b" "ab" 1))
(test-assert "SRE fixed-width lookbehind"
  (rx-match? '(: (look-behind "a") "b") "ab"))

(test-assert "rx scoped caseless matching" (rx-match? "(?i:ab)c" "ABc"))
(test-assert "rx caseless backreference" (rx-match? "^(?i)(ab)\\1$" "abAB"))
(test-assert "rx dotall" (rx-match? "(?s)a.c" "a\nc"))
(test-assert "rx extended mode" (rx-match? "(?x)a \\s+ b # comment\n" "a b"))
(test-assert "rx disabled multiline" (not (rx-match? "(?-m)^b" "a\nb")))
(test-assert "rx final-newline anchor" (rx-match? "b\\Z" "a\nb\n"))
(test-equal "rx replace-all preserves characters around empty matches" "|a|b|"
  (rx-replace-all "" "ab" "|"))
(test-equal "rx split uses empty delimiters" '("" "a" "b" "")
  (rx-split "" "ab"))
(test-equal "object split uses empty delimiters" '("" "a" "b" "")
  (regexp-split (regexp "") "ab"))
(test-assert "rx Unicode general category" (rx-match? "\\p{L}+" "日abc"))
(test-assert "rx Unicode script" (rx-match? "\\p{Script=Greek}+" "αΩ"))
(test-assert "rx Unicode binary property" (rx-match? "\\p{Emoji}" "🙂"))
(test-assert "rx negated Unicode property" (not (rx-match? "^\\P{L}+$" "abc")))
(test-assert "rx DFA failure does not consume backtrack budget"
  (parameterize ((regexp-backtrack-limit 1))
    (not (rx-match? "(a|aa)+b|c" (make-string 30 #\a)))))
(test-assert "rx anchored DFA boolean"
  (rx-prefix-match? "(a|aa)+b|c" "aaab" 0))
(test-assert "rx caseless periodic search"
  (rx-match? "(?i)abcaa" (string-append (make-string 100 #\a) "ABcAa")))
(test-assert "rx extended leading anchor" (rx-match? "(?x)^b" "a\nb"))
(test-assert "rx conditional branches" (rx-match? "^(a)?b(?(1)c|d)$" "bd"))
(test-assert "rx recursive balanced parentheses"
  (rx-match? "^(\\((?:[^()]|(?1))*\\))$" "(a(b)c)"))
(test-assert "rx PRUNE failure continuation"
  (not (rx-match? "^(?:a(*PRUNE)b|ac)" "ac")))
(test-assert "rx COMMIT aborts search" (not (rx-match? "(?:a(*COMMIT)b|ac)" "xac")))
(test-assert "rx ACCEPT ends the match" (rx-match? "^a(*ACCEPT)b$" "a"))

(test-equal "literal alternation shared-prefix match span" '(2 8)
  (let ((m (rx-match "(?:alpha|alpine|beta|gamma)" "xxalpine")))
    (list (regexp-match-start m) (regexp-match-end m))))
(test-assert "prefix alternation falls back in original order"
  (rx-match? "^(?:foo|foobar)c$" "foobarc"))
(test-assert "longest prefix alternative retains original order"
  (rx-match? "^(?:foobar|foo)c$" "foobarc"))
(test-equal "literal alternation shared-prefix count" 4
  (rx-count "(?:alpha|alpine|beta|gamma)" "alpha beta gamma alpine "))

;; replace / replace-all / split equivalence between public macro APIs
(define-syntax check-replace
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text subst)
       #'(begin
           (test-equal "replace public macro == rx macro"
             (regexp-replace pat text subst)
             (rx-replace pat text subst))
           (test-equal "replace-all public macro == rx macro"
             (regexp-replace-all pat text subst)
             (rx-replace-all pat text subst)))))))

(define-syntax check-replacements
  (lambda (stx)
    (syntax-case stx ()
      ((_ (pat text subst) ...)
       #'(begin (check-replace pat text subst) ...)))))

(check-replacements
  ("b+" "abbbc" "X")
  ("(\\w+)@(\\w+)" "a@b c@d" "\\2.\\1")
  ("a" "aba" "[\\0]")
  ("" "ab" "|")
  ("(?<x>foo)(?<y>bar)" "foobar" "\\k<y>\\k<x>")
  ("(a)(b)" "ab" "\\2\\1")
  ("z" "abc" "Q")
  ("\\d+" "a1b22" "#"))

(test-equal "split macro 1" (regexp-split "," "a,b,,c") (rx-split "," "a,b,,c"))
(test-equal "split macro 2" (regexp-split "\\s+" " a  b ") (rx-split "\\s+" " a  b "))
(test-equal "split macro 3" (regexp-split "z" "abc") (rx-split "z" "abc"))

(test-equal "rx-fold match objects stay independent"
  '("12" "34")
  (let ((matches
         (reverse (rx-fold "(\\d+)" (lambda (m acc) (cons m acc))
                           '() "12 34"))))
    (map (lambda (m) (regexp-match-submatch m 1)) matches)))

;; define-rx / static objects / count / lexer / rx composition
(test-equal "define-rx searcher"
  '(7 . #((5 . 7)))
  (let ()
    (define-rx digits "\\d+")
    (digits "call 12-34 now" 0)))

(test-equal "define-rx results are independent"
  '(2 (0 . 2) 5 (3 . 5))
  (let ()
    (define-rx digits "(\\d+)")
    (let ((first (digits "12 34" 0)))
      (let ((second (digits "12 34" 3)))
        (list (car first) (vector-ref (cdr first) 1)
              (car second) (vector-ref (cdr second) 1))))))

(test-equal "define-static-regexp returns a compatible regexp object"
  '(#t "user" "example.com")
  (let ()
    (define-static-regexp re "([a-z]+)@([a-z]+\\.com)")
    (let ((m (regexp-match re "xx user@example.com")))
      (list (regexp? re) (regexp-match-submatch m 1)
            (regexp-match-submatch m 2)))))

(test-equal "define-static-regexp supports named groups"
  '("abc" (word))
  (let ()
    (define-static-regexp re "(?<word>[a-z]+)")
    (let ((m (regexp-match re "abc")))
      (list (regexp-match-submatch m 'word) (regexp-match-names m)))))

(test-equal "define-static-regexp supports SRE"
  "123"
  (let ()
    (define-static-regexp re '(group number (+ numeric)))
    (regexp-match-submatch (regexp-match re "abc123") 'number)))

(test-assert "define-static-regexp rejects variable patterns"
  (guard (e (else #t))
    (let ((pattern "[0-9]+"))
      (let ()
        (define-static-regexp re pattern)
        (regexp-match? re "abc123")))))

(define-syntax check-count
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       #'(test-equal (format #f "rx-count ~s on ~s" 'pat 'text)
           (regexp-fold 'pat (lambda (m n) (+ n 1)) 0 'text)
           (rx-count 'pat 'text))))))

(check-count "" "abc")
(check-count "a*" "baa b")
(check-count "a{0}" "ab")
(check-count "(?=b)" "ab b")
(check-count "(?!a)" "aba")
(check-count "\\b" "a bb c")
(check-count "^" "a\nb\n")
(check-count "(a)?\\1" "ba")
(check-count "([a-z]+)" "ab 12 cd")
(check-count "(ab)\\1" "abab x abab")
(check-count "🙂" "a🙂b🙂")

(test-equal "anchored match returns captures at the requested position"
  "abc"
  (regexp-match-submatch (rx-match-at "([a-z]+)" "123abc" 3) 1))
(test-assert "prefix match succeeds at the requested position"
  (rx-prefix-match? "[a-z]+" "123abc" 3))
(test-assert "prefix match does not search ahead"
  (not (rx-prefix-match? "[a-z]+" "123abc" 0)))
(test-assert "anchored APIs reject variable patterns"
  (guard (e (else #t))
    (let ((pattern "[a-z]+"))
      (and (rx-prefix-match? pattern "123abc" 3)
           (not (rx-prefix-match? pattern "123abc" 0))
           (rx-match-at pattern "123abc" 3)))))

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

(test-equal "lexer dispatch preserves rule priority"
  '(if "if" 2)
  (let ()
    (define-lexer next-token
      (("if") 'if)
      (("[a-z]+") 'word)
      (("i") 'short))
    (call-with-values
        (lambda () (next-token "if" 0))
      (lambda (token lexeme end) (list token lexeme end)))))

(test-equal "lexer dispatch retains nullable rules"
  '(empty "" 0)
  (let ()
    (define-lexer next-token
      (("a*") 'empty)
      (("b") 'b))
    (call-with-values
        (lambda () (next-token "b" 0))
      (lambda (token lexeme end) (list token lexeme end)))))

(test-equal "lexer dispatch handles non-ASCII text conservatively"
  '(other "λ" 1)
  (let ()
    (define-lexer next-token
      (("🙂") 'emoji)
      ((".") 'other))
    (call-with-values
        (lambda () (next-token "λ" 0))
      (lambda (token lexeme end) (list token lexeme end)))))

(test-equal "lexer trie keeps an earlier shorter match"
  '(int "int" 3)
  (let ()
    (define-lexer next-token
      (("if") 'if)
      (("int") 'int)
      (("integer") 'integer)
      (("i") 'i))
    (call-with-values
        (lambda () (next-token "integer" 0))
      (lambda (token lexeme end) (list token lexeme end)))))

(test-equal "lexer trie keeps an earlier longer match"
  '(integer "integer" 7)
  (let ()
    (define-lexer next-token
      (("integer") 'integer)
      (("int") 'int)
      (("if") 'if))
    (call-with-values
        (lambda () (next-token "integer" 0))
      (lambda (token lexeme end) (list token lexeme end)))))

(test-equal "lexer trie preserves skip actions"
  '(if "if" 3)
  (let ()
    (define-lexer next-token
      ((" ") 'skip)
      (("if") 'if)
      (("int") 'int))
    (call-with-values
        (lambda () (next-token " if" 0))
      (lambda (token lexeme end) (list token lexeme end)))))

(test-equal "rx quasiquote composition"
  #t
  (rx-match? (rx `(: ,'(: "user" "-") (+ numeric))) "user-1234"))

;; dynamic patterns are rejected instead of falling back to another engine
(let ((pat "(a+)(b*)")
      (text "xxaaabby"))
  (test-assert "rx-match? rejects dynamic patterns"
    (guard (e (else #t)) (rx-match? pat text)))
  (test-assert "rx-fold rejects dynamic patterns"
    (guard (e (else #t)) (rx-fold pat (lambda (m n) (+ n 1)) 0 text)))
  (test-assert "rx-count rejects dynamic patterns"
    (guard (e (else #t)) (rx-count pat text)))
  (test-assert "public API rejects dynamic patterns"
    (guard (e (else #t)) (regexp-match? pat text))))

(let ((runner-fail-count (test-runner-fail-count (test-runner-get))))
  (test-end)
  (exit (if (zero? runner-fail-count) 0 1)))
