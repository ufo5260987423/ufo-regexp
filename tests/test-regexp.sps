#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Tests for (ufo regexp).
;; SPDX-License-Identifier: MIT
#!r6rs

(import (rnrs (6)) (only (chezscheme) expand interaction-environment)
        (srfi :64 testing) (ufo regexp))

(define-syntax match-sub
  (syntax-rules ()
    ((_ re text group ...)
     (let ((m (regexp-match re text)))
       (and m (apply regexp-match-submatch m (list group ...)))))))

(define (expand-regexp pattern)
  (expand (list 'regexp pattern) (interaction-environment)))

(test-begin "ufo-regexp macro-only public API")

;;; ------------------------------------------------------------------
;;; Basic matching
;;; ------------------------------------------------------------------

(test-group "literals"
  (test-assert "simple" (regexp-match? "abc" "abc"))
  (test-assert "substring" (regexp-match? "bc" "abcd"))
  (test-assert "search finds middle" (regexp-match? "b+" "aabbbcc"))
  (test-assert "no match" (not (regexp-match? "xyz" "abcdef")))
  (test-assert "unicode literal" (regexp-match? "日本" "你好日本世界"))
  (test-assert "empty pattern matches" (regexp-match? "" "abc"))
  (test-equal "empty pattern at 0"
    "" (regexp-match-submatch (regexp-match "" "abc")))
  (let ((text (string-append (make-string 100 #\a) "abcaa")))
    (test-equal "periodic literal fallback finds match"
      '(100 105)
      (let ((m (regexp-match "abcaa" text)))
        (list (regexp-match-start m) (regexp-match-end m))))
    (test-equal "periodic literal fallback honors start offset"
      '(100 105)
      (let ((m (regexp-match "abcaa" text 40)))
        (list (regexp-match-start m) (regexp-match-end m))))
    (test-assert "periodic literal fallback rejects missing match"
      (not (regexp-match? "abcaa" (make-string 100 #\a))))))

(test-group "dot"
  (test-assert "matches any char" (regexp-match? "a.c" "abc"))
  (test-assert "matches any char 2" (regexp-match? "a.c" "axc"))
  (test-assert "not newline" (not (regexp-match? "a.c" "a\nc")))
  (test-assert "matches unicode" (regexp-match? "a.c" "a日c")))

(test-group "Unicode properties"
  (test-assert "general letter category" (regexp-match? "\\p{L}+" "日abc"))
  (test-assert "short general category" (regexp-match? "\\pL+" "日abc"))
  (test-assert "specific general category" (regexp-match? "\\p{Lu}+" "ABC"))
  (test-assert "general category assignment" (regexp-match? "\\p{gc=Lu}+" "ABC"))
  (test-assert "Greek script" (regexp-match? "\\p{Script=Greek}+" "αΩ"))
  (test-assert "short script assignment" (regexp-match? "\\p{sc=Greek}+" "αΩ"))
  (test-assert "bare script name" (regexp-match? "\\p{Han}+" "日本"))
  (test-assert "negated Unicode property"
    (and (regexp-match? "\\P{L}+" "123")
         (not (regexp-match? "\\P{L}+" "abc"))))
  (test-assert "Unicode property in class"
    (regexp-match? "^[\\p{Greek}\\p{Nd}]+$" "αΩ12"))
  (test-assert "negated Unicode property in class"
    (regexp-match? "^[^\\p{L}]+$" "123"))
  (test-assert "binary alphabetic property" (regexp-match? "\\p{Alphabetic}+" "日abc"))
  (test-assert "Unicode white space" (regexp-match? "\\p{White_Space}" " "))
  (test-assert "Emoji property" (regexp-match? "\\p{Emoji}" "🙂"))
  (test-assert "Extended pictographic property"
    (regexp-match? "\\p{Extended_Pictographic}" "🙂"))
  (test-assert "caseless Unicode property" (regexp-match? "^(?i)\\p{Lu}+$" "abc"))
  (test-assert "unknown Unicode property is rejected"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "\\p{Not_A_Real_Property}")
      #f)))

(test-group "alternation"
  (test-assert "first branch" (regexp-match? "cat|dog" "I have a cat"))
  (test-assert "second branch" (regexp-match? "cat|dog" "I have a dog"))
  (test-assert "no branch" (not (regexp-match? "cat|dog" "I have a cow")))
  (test-equal "alternation capture"
    "b" (match-sub "(a|b)c" "bc" 1))
  (test-assert "empty branch" (regexp-match? "a|" ""))
  (test-assert "empty branch 2" (regexp-match? "a|" "a"))
  (test-equal "literal alternation with shared prefixes" "alpine"
    (match-sub "(?:alpha|alpine|beta|gamma)" "xxalpine"))
  (test-assert "prefix alternation retains ordered backtracking"
    (regexp-match? "^(?:foo|foobar)c$" "foobarc")))

(test-group "anchors"
  (test-assert "^ matches start" (regexp-match? "^abc" "abcdef"))
  (test-assert "^ fails mid" (not (regexp-match? "^bc" "abc")))
  (test-assert "$ matches end" (regexp-match? "def$" "abcdef"))
  (test-assert "$ fails mid" (not (regexp-match? "de$" "defg")))
  (test-assert "^$ empty string" (regexp-match? "^$" ""))
  (test-assert "^ after newline" (regexp-match? "^b" "a\nb"))
  (test-assert "$ before newline" (regexp-match? "b$" "a\nb\nc"))
  (test-assert "\\A only start" (not (regexp-match? "\\Ab" "a\nb")))
  (test-assert "\\z only end" (regexp-match? "c\\z" "a\nc"))
  (test-assert "\\Z allows one final newline" (regexp-match? "b\\Z" "a\nb\n"))
  (test-assert "\\z rejects a final newline" (not (regexp-match? "b\\z" "a\nb\n"))))

(test-group "inline options"
  (test-assert "caseless literals" (regexp-match? "(?i)abc" "xxAbC"))
  (test-assert "caseless scoped group" (regexp-match? "(?i:ab)c" "ABc"))
  (test-assert "caseless scope ends at group" (not (regexp-match? "(?i:ab)c" "ABC")))
  (test-assert "caseless negated scope" (regexp-match? "(?i:ab(?-i:cd))" "ABcd"))
  (test-assert "caseless character class" (regexp-match? "(?i)[a-z]+" "AbC"))
  (test-assert "caseless negated character class"
    (not (regexp-match? "^(?i)[^a]+$" "A")))
  (test-assert "Unicode simple case folding" (regexp-match? "^(?i)σ$" "ς"))
  (test-assert "caseless backreference" (regexp-match? "^(?i)(ab)\\1$" "abAB"))
  (test-assert "caseless named backreference"
    (regexp-match? "^(?i)(?<x>ab)\\k<x>$" "abAB"))
  (test-assert "backreference options use reference scope"
    (not (regexp-match? "^(?i:(ab))\\1$" "abAB")))
  (test-assert "dotall" (regexp-match? "(?s)a.c" "a\nc"))
  (test-assert "dotall scoped and disabled"
    (not (regexp-match? "^(?s:a(?-s:.))$" "a\n\n")))
  (test-assert "multiline can be disabled"
    (not (regexp-match? "(?-m)^b" "a\nb")))
  (test-assert "single-line dollar is not multiline"
    (not (regexp-match? "(?-m)b$" "a\nb\nc")))
  (test-assert "single-line dollar allows final newline"
    (regexp-match? "(?-m)b$" "a\nb\n"))
  (test-assert "extended whitespace and comments"
    (regexp-match? "(?x) a \\s+ b # comment\n" "a b"))
  (test-assert "extended escaped hash" (regexp-match? "(?x)a\\#b" "a#b"))
  (test-assert "extended mode leaves classes intact"
    (regexp-match? "^(?x)[ a]+$" " a"))
  (test-assert "extended option preserves leading-anchor optimization"
    (regexp-match? "(?x)^b" "a\nb"))
  (let ((text (string-append (make-string 100 #\a) "NeEdLe")))
    (test-equal "caseless BMH finds mixed-case literal" '(100 106)
      (let ((m (regexp-match "(?i)needle" text)))
        (list (regexp-match-start m) (regexp-match-end m))))
    (test-assert "caseless BMH rejects a different final character"
      (not (regexp-match? "(?i)needlf" text))))
  (let ((text (string-append (make-string 100 #\a) "ABcAa")))
    (test-assert "caseless periodic literal uses the KMP fallback"
      (regexp-match? "(?i)abcaa" text))))

(test-group "word boundaries"
  (test-assert "\\b before word" (regexp-match? "\\bfoo" "a foo"))
  (test-assert "\\b no mid-word" (not (regexp-match? "\\bfoo" "afood")))
  (test-assert "\\b after word" (regexp-match? "foo\\b" "foo bar"))
  (test-assert "\\B mid-word" (regexp-match? "\\Bfoo" "afood"))
  (test-assert "\\B not isolated"
    (not (regexp-match? "\\Bfoo\\B" "a foo b")))
  (test-assert "underscore is word char (no boundary inside _foo)"
    (not (regexp-match? "\\bfoo" "_foo")))
  (test-assert "boundary after underscore start"
    (regexp-match? "\\b_foo" " _foo")))

;;; ------------------------------------------------------------------
;;; Quantifiers
;;; ------------------------------------------------------------------

(test-group "greedy quantifiers"
  (test-equal "* takes all" "abbbbc" (match-sub "ab*c" "abbbbc"))
  (test-equal "* zero" "ac" (match-sub "ab*c" "ac"))
  (test-equal "+ takes all" "abbc" (match-sub "ab+c" "abbc"))
  (test-assert "+ needs one" (not (regexp-match? "ab+c" "ac")))
  (test-equal "? one" "abc" (match-sub "ab?c" "abc"))
  (test-equal "? zero" "ac" (match-sub "ab?c" "ac"))
  (test-equal "{m} exact" "aa" (match-sub "a{2}" "aaaa"))
  (test-assert "{m} exact fail" (not (regexp-match? "^a{3}$" "aa")))
  (test-assert "{m,} at least" (regexp-match? "^a{2,}$" "aaaa"))
  (test-assert "{m,} too few" (not (regexp-match? "^a{3,}$" "aa")))
  (test-assert "{m,n} in range" (regexp-match? "^a{2,3}$" "aaa"))
  (test-assert "{m,n} too many" (not (regexp-match? "^a{2,3}$" "aaaa")))
  (test-equal "{0} empty" "b" (match-sub "a{0}b" "b"))
  (test-assert "{0,0} matches empty" (regexp-match? "a{0,0}b" "ab")))

(test-group "lazy quantifiers"
  (test-equal "*? minimal" "b" (match-sub "a(.*?)c" "abcabc" 1))
  (test-equal "*? minimal single char" "b" (match-sub "a(.*?)c" "abc" 1))
  (test-equal "*? minimal empty" "" (match-sub "a(.*?)c" "ac" 1))
  (test-equal "+? minimal" "bbb" (match-sub "a(.+?)c" "abbbc" 1))
  (test-equal "?? minimal" "" (match-sub "a(.??)b" "ab" 1))
  (test-equal "?? with char" "x" (match-sub "a(.??)b" "axb" 1))
  (test-equal "{m,n}? lazy" "a" (match-sub "a{1,3}?" "aaa"))
  (test-equal "greedy vs lazy"
    '("bbb" "bbb")
    (list (match-sub "a(b+)c" "abbbc" 1)
          (match-sub "a(b+?)c" "abbbc" 1))))

(test-group "repetition of groups"
  (test-equal "(ab)*"
    "ab" (match-sub "^(ab)*$" "ababab" 1))
  (test-assert "(ab)+c" (regexp-match? "^(?:ab)+c$" "ababc"))
  (test-equal "nested repetition"
    "ab" (match-sub "((a|b)+)" "zabz" 1)))

;;; ------------------------------------------------------------------
;;; Character classes and escapes
;;; ------------------------------------------------------------------

(test-group "character classes"
  (test-assert "basic class" (regexp-match? "[abc]+" "cab"))
  (test-assert "class range" (regexp-match? "[a-c]+" "abcab"))
  (test-assert "class fails out of range" (not (regexp-match? "^[a-c]+$" "abcd")))
  (test-assert "negated class" (regexp-match? "[^abc]+" "xyz"))
  (test-assert "negated fails" (not (regexp-match? "^[^abc]+$" "abx")))
  (test-assert "multiple ranges" (regexp-match? "[a-cA-C0-2]+" "aB1"))
  (test-assert "trailing dash literal" (regexp-match? "[a-]b" "-b"))
  (test-assert "leading dash literal" (regexp-match? "[-a]b" "-b"))
  (test-assert "] first is literal" (regexp-match? "[]a]" "]"))
  (test-assert "^ not first is literal" (regexp-match? "[a^]b" "^b"))
  (test-assert "dash between ranges" (regexp-match? "[a-b-c]" "-"))
  (test-equal "class capture"
    "987" (match-sub "[a-z]+([0-9]+)" "abx987" 1)))

(test-group "class escapes"
  (test-assert "\\d" (regexp-match? "\\d+" "abc123"))
  (test-assert "\\D" (regexp-match? "\\D+" "123abc"))
  (test-assert "\\w" (regexp-match? "\\w+" "!?hello_9"))
  (test-assert "\\W" (regexp-match? "\\W+" "abc!?"))
  (test-assert "\\s" (regexp-match? "a\\sb" "a b"))
  (test-assert "\\s tab" (regexp-match? "a\\sb" "a\tb"))
  (test-assert "\\S" (regexp-match? "a\\Sb" "axb"))
  (test-assert "\\S not space" (not (regexp-match? "^a\\Sb$" "a b")))
  (test-assert "\\d inside class" (regexp-match? "[\\d]+" "abc123"))
  (test-assert "\\w inside class" (regexp-match? "[\\w.]+" "hi.there!"))
  (test-assert "\\s inside class" (regexp-match? "[a\\s]+" "b a c"))
  (test-assert "negated set in class" (regexp-match? "[^\\d]+" "123abc")))

(test-group "escapes"
  (test-assert "\\n" (regexp-match? "a\\nb" "a\nb"))
  (test-assert "\\t" (regexp-match? "a\\tb" "a\tb"))
  (test-assert "\\r" (regexp-match? "a\\rb" "a\rb"))
  (test-assert "\\x41" (regexp-match? "\\x41B" "AB"))
  (test-assert "\\u0041" (regexp-match? "\\u0041" "A"))
  (test-assert "escaped dot" (regexp-match? "a\\.b" "a.b"))
  (test-assert "escaped star" (regexp-match? "a\\*b" "a*b"))
  (test-assert "escaped paren" (regexp-match? "\\(a\\)" "(a)"))
  (test-assert "escaped bracket" (regexp-match? "a\\]b" "a]b"))
  (test-assert "escaped backslash" (regexp-match? "a\\\\b" "a\\b"))
  (test-assert "escaped caret" (regexp-match? "a\\^b" "a^b"))
  (test-assert "escaped dollar" (regexp-match? "a\\$b" "a$b"))
  (test-assert "escaped pipe" (regexp-match? "a\\|b" "a|b"))
  (test-assert "escaped plus" (regexp-match? "a\\+b" "a+b"))
  (test-assert "escaped question" (regexp-match? "a\\?b" "a?b"))
  (test-assert "escaped brace" (regexp-match? "a\\{b" "a{b")))

;;; ------------------------------------------------------------------
;;; Groups, captures and backreferences
;;; ------------------------------------------------------------------

(test-group "capturing groups"
  (test-equal "basic group" "b" (match-sub "a(b)c" "abc" 1))
  (test-equal "whole match" "abbbc" (match-sub "a(b+)c" "abbbc"))
  (test-equal "multiple groups"
    '("a" "b") (list (match-sub "(a)(b)" "ab" 1) (match-sub "(a)(b)" "ab" 2)))
  (test-equal "nested groups"
    '("ab" "a" "b")
    (list (match-sub "((a)(b))" "ab" 1)
          (match-sub "((a)(b))" "ab" 2)
          (match-sub "((a)(b))" "ab" 3)))
  (test-assert "unset group is #f" (not (match-sub "(a)?b" "b" 1)))
  (test-equal "count includes group 0" 3 (regexp-match-count (regexp-match "(a)(b)" "ab")))
  (test-equal "start/end accessors"
    '(1 4)
    (let ((m (regexp-match "b+" "abbbc")))
      (list (regexp-match-start m) (regexp-match-end m))))
  (test-equal "group start/end"
    '(1 4)
    (let ((m (regexp-match "a(b+)c" "abbbc")))
      (list (regexp-match-start m 1) (regexp-match-end m 1))))
  (test-equal "group re-capture in repetition"
    "b" (match-sub "^(?:a(b))+$" "abab" 1)))

(test-group "named groups"
  (test-equal "named group" "foo"
    (match-sub "(?<word>\\w+)" "  foo " 'word))
  (test-equal "named group by index too" "foo"
    (match-sub "(?<word>\\w+)" "  foo " 1))
  (test-equal "names listed" '(word)
    (regexp-match-names (regexp-match "(?<word>\\w+)" "foo")))
  (test-equal "multiple names" '(a b)
    (let ((m (regexp-match "(?<a>x)(?<b>y)" "xy")))
      (regexp-match-names m))))

(test-group "backreferences"
  (test-equal "numeric backref" "aa" (match-sub "(a)\\1" "aa"))
  (test-equal "numeric backref 2" "foo"
    (match-sub "(\\w+) \\1" "foo foo" 1))
  (test-assert "numeric backref fail"
    (not (regexp-match? "(a)\\1" "ab")))
  (test-equal "named backref" "aa"
    (match-sub "(?<x>a)\\k<x>" "aa"))
  (test-equal "named backref words"
    "foo" (match-sub "(?<w>\\w+)\\s+\\k<w>" "foo  foo" 'w))
  (test-assert "unset backref matches empty" (regexp-match? "(a)?\\1b" "b"))
  (test-equal "backref of group in alternation"
    "bb" (match-sub "(a|b)\\1" "bb"))
  (test-assert "lookahead keeps captures" (regexp-match? "(?=(a+))\\1b" "aab"))
  (test-equal "backref after quantified group"
    "abab" (match-sub "^([ab]+)\\1$" "abab")))

;;; ------------------------------------------------------------------
;;; Lookahead
;;; ------------------------------------------------------------------

(test-group "lookahead"
  (test-assert "positive" (regexp-match? "a(?=b)" "ab"))
  (test-assert "positive fail" (not (regexp-match? "a(?=b)" "ac")))
  (test-equal "positive is zero-width"
    "a" (match-sub "a(?=b)" "ab"))
  (test-assert "negative" (regexp-match? "a(?!b)" "ac"))
  (test-assert "negative fail" (not (regexp-match? "a(?!b)" "ab")))
  (test-assert "negative at word level"
    (regexp-match? "\\w+(?!\\s)" "hello!"))
  (test-equal "lookahead group capture"
    "b" (match-sub "a(?=(b))" "ab" 1))
  (test-assert "negative lookahead no capture"
    (not (match-sub "a(?!(x))c" "ac" 1)))
  (test-assert "lookahead then consume"
    (regexp-match? "(?=[a-z]+)[a-m]+" "hello"))
  (test-assert "lookahead can backtrack"
    (regexp-match? "(?=(a+))a*b\\1" "aabaa"))
  (test-assert "nested lookahead"
    (regexp-match? "a(?=b(?=c))" "abc")))

(test-group "lookbehind"
  (test-assert "positive fixed-width lookbehind"
    (regexp-match? "(?<=foo)bar" "foobar"))
  (test-equal "positive lookbehind is zero-width" '(3 6)
    (let ((m (regexp-match "(?<=foo)bar" "foobar")))
      (list (regexp-match-start m) (regexp-match-end m))))
  (test-assert "positive lookbehind rejects wrong suffix"
    (not (regexp-match? "(?<=foo)bar" "fobar")))
  (test-assert "negative fixed-width lookbehind"
    (regexp-match? "(?<!foo)bar" "xxbar"))
  (test-assert "negative lookbehind rejects match"
    (not (regexp-match? "(?<!foo)bar" "foobar")))
  (test-assert "negative lookbehind succeeds at text start"
    (regexp-match? "(?<!a)b" "b"))
  (test-assert "equal-length alternatives in lookbehind"
    (regexp-match? "(?<=ab|cd)x" "xxcdx"))
  (test-assert "fixed bounded repetition in lookbehind"
    (regexp-match? "(?<=a{2})b" "aab"))
  (test-equal "lookbehind captures remain visible" "b"
    (match-sub "(?<=a(b))c" "abc" 1))
  (test-assert "lookbehind capture can feed a backreference"
    (regexp-match? "(?<=(a))\\1" "aa"))
  (test-assert "SRE lookbehind forms"
    (and (regexp-match? '(look-behind "ab") "ab")
         (regexp-match? '(: (look-behind "a") "b") "ab")
         (regexp-match? '(: (neg-look-behind "a") "b") "cb")))
  (test-assert "variable-width lookbehind is rejected at expansion"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "(?<=a+)b")
      #f))
  (test-assert "unequal alternation lookbehind is rejected at expansion"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "(?<=a|bc)x")
      #f)))

(test-group "atomic and possessive"
  (test-assert "atomic group cuts alternation backtracking"
    (not (regexp-match? "^(?>a|ab)c$" "abc")))
  (test-assert "non-atomic group retains alternation backtracking"
    (regexp-match? "^(?:a|ab)c$" "abc"))
  (test-assert "possessive quantifier cuts repetition backtracking"
    (not (regexp-match? "^a++a$" "aaa")))
  (test-assert "atomic failure restores captures"
    (not (match-sub "^(?:(?>a(b))c|ab)$" "ab" 1)))
  (test-equal "atomic success preserves captures for backreferences"
    "b" (match-sub "^(?>a(b))\\1$" "abb" 1))
  (test-assert "nested atomic failure restores all captures"
    (not (match-sub "^(?:(?>a(?>b(c))d|ab))e$" "abe" 1)))
  (test-assert "capture undo log grows and preserves backreferences"
    (regexp-match? "^(?>a(b)(c)(d)(e)(f)(g)(h))\\6\\5\\4\\3\\2\\1$"
                   "abcdefghgfedcb")))

;;; ------------------------------------------------------------------
;;; Whole-text API
;;; ------------------------------------------------------------------

(test-group "replace"
  (test-equal "basic replace" "aXc" (regexp-replace "b+" "abbbc" "X"))
  (test-equal "no match unchanged" "xyz" (regexp-replace "b+" "xyz" "X"))
  (test-equal "replace first only" "aXbc" (regexp-replace "b" "abbc" "X"))
  (test-equal "template numbered" "b.a"
    (regexp-replace "(\\w+)@(\\w+)" "a@b" "\\2.\\1"))
  (test-equal "template named" "barfoo"
    (regexp-replace "(?<x>foo)(?<y>bar)" "foobar" "\\k<y>\\k<x>"))
  (test-equal "template whole match" "[a]ba"
    (regexp-replace "a" "aba" "[\\0]"))
  (test-equal "template backslash" "a\\b"
    (regexp-replace "X" "aXb" "\\\\"))
  (test-equal "procedure subst" "aXa"
    (regexp-replace "b" "aba" (lambda (m) "X")))
  (test-equal "procedure sees match" "abc<w>"
    (regexp-replace "<(\\w+)>" "abc<w>"
      (lambda (m) (string-append "<" (regexp-match-submatch m 1) ">"))))
  (test-equal "short named template runtime error"
    "bad \\k<name> in template"
    (guard (e (else (condition-message e)))
      (regexp-replace (regexp "a") "a" "\\k")))
  (test-equal "short named template expansion error"
    "bad \\k<name> in template"
    (guard (e (else (condition-message e)))
      (expand '(regexp-replace "a" "a" "\\k")
              (interaction-environment)))))

(test-group "replace-all"
  (test-equal "all replaced" "XbXcX" (regexp-replace-all "a" "abaca" "X"))
  (test-equal "template all" "b.a d.c"
    (regexp-replace-all "(\\w+)@(\\w+)" "a@b c@d" "\\2.\\1"))
  (test-equal "empty match positions" "|a|b|"
    (regexp-replace-all "" "ab" "|"))
  (test-equal "empty match on empty text" "|"
    (regexp-replace-all "" "" "|"))
  (test-equal "empty unicode match advances one character" "|日|b|"
    (regexp-replace-all "" "日b" "|"))
  (test-equal "nullable zero-width repetition advances replace-all" "X2X_X"
    (regexp-replace-all "(?:(?![ab]))+" "2_" "X"))
  (test-equal "no match" "hello" (regexp-replace-all "z" "hello" "Z"))
  (test-equal "procedure all" "a*b*c*"
    (regexp-replace-all "\\d" "a1b2c3"
      (lambda (m) "*")))
  (test-equal "object all replaced" "XbXcX"
    (let ((re (regexp "a")))
      (regexp-replace-all re "abaca" "X")))
  (test-equal "object empty match positions" "|a|b|"
    (let ((re (regexp "")))
      (regexp-replace-all re "ab" "|"))))

(test-group "split"
  (test-equal "basic split" '("a" "b" "c") (regexp-split "," "a,b,c"))
  (test-equal "empty fields kept" '("a" "b" "" "c") (regexp-split "," "a,b,,c"))
  (test-equal "no match" '("abc") (regexp-split "," "abc"))
  (test-equal "whitespace" '("" "the" "quick" "brown" "")
    (regexp-split "\\s+" " the quick  brown "))
  (test-equal "split on word" '("" "1" "22" "333" "")
    (regexp-split "\\D+" "a1b22c333d"))
  (test-equal "captured group ignored" '("a" "b")
    (regexp-split "(,)" "a,b"))
  (test-equal "trailing delimiter" '("a" "b" "")
    (regexp-split "," "a,b,"))
  (test-equal "empty delimiter" '("" "a" "b" "")
    (regexp-split "" "ab"))
  (test-equal "empty delimiter on empty text" '("" "")
    (regexp-split "" ""))
  (test-equal "empty delimiter between Unicode characters" '("" "日" "b" "")
    (regexp-split "" "日b"))
  (test-equal "zero-width delimiter" '("" "ab\n" "cd")
    (regexp-split "^" "ab\ncd"))
  (test-equal "nullable zero-width repetition advances split" '("" "2" "_" "")
    (regexp-split "(?:(?![ab]))+" "2_")))

(test-group "fold"
  (test-equal "count matches" 4
    (regexp-fold "\\w+" (lambda (m acc) (+ acc 1)) 0 "the quick brown fox"))
  (test-equal "collect submatches"
    '("12" "34" "56")
    (reverse (regexp-fold "\\d+"
                          (lambda (m acc) (cons (regexp-match-submatch m) acc))
                          '()
                          "12-34-56")))
  (test-equal "fold with no matches" '()
    (regexp-fold "\\d" cons '() "abc"))
  (test-equal "fold unused match preserves backreferences" 2
    (regexp-fold "(a)\\1" (lambda (m n) (+ n 1)) 0 "aa aa"))
  (test-equal "fold unused match counts empty matches" 3
    (regexp-fold "" (lambda (m n) (+ n 1)) 0 "ab"))
  (test-equal "nullable zero-width repetition advances fold" 3
    (regexp-fold "(?:(?![ab]))+" (lambda (m n) (+ n 1)) 0 "2_"))
  (test-equal "nested nullable repetition advances fold" 3
    (regexp-fold "(?:a?)+" (lambda (m n) (+ n 1)) 0 "ba")))

(test-group "regexp object"
  (test-assert "regexp?" (regexp? (regexp "a")))
  (test-assert "regexp? false" (not (regexp? "a")))
  (test-assert "regexp idempotent" (regexp? (regexp (regexp "a"))))
  (test-equal "reusable" '("b" "b")
    (let ((re (regexp "a(b)c")))
      (list (match-sub re "abc" 1) (match-sub re "xabcy" 1))))
  (test-equal "start offset" "a"
    (regexp-match-submatch (regexp-match "a" "abca" 2))))

;;; ------------------------------------------------------------------
;;; SRE syntax
;;; ------------------------------------------------------------------

(test-group "SRE literals"
  (test-assert "string literal" (regexp-match? '(seq "foo") "afoob"))
  (test-assert "plain string SRE" (regexp-match? "foo" "afoob"))
  (test-assert "char literal" (regexp-match? #\a "cat"))
  (test-assert "seq of chars" (regexp-match? '(: #\a #\b) "zab"))
  (test-assert "empty seq" (regexp-match? '(:) "anything")))

(test-group "SRE combinators"
  (test-equal "seq" "34"
    (match-sub '(: (group n (+ numeric)) "-" (group m (+ numeric)))
               "call 12-34 now" 'm))
  (test-assert "or" (regexp-match? '(or "cat" "dog") "hotdog"))
  (test-assert "or pipe alias" (regexp-match? '(: "a" (or "x" "y")) "ay"))
  (test-assert "star" (regexp-match? '(: "a" (* "b") "c") "abbbc"))
  (test-assert "star zero" (regexp-match? '(: "a" (* "b") "c") "ac"))
  (test-assert "plus" (regexp-match? '(: "a" (+ "b") "c") "abbc"))
  (test-assert "opt" (regexp-match? '(: "a" (? "b") "c") "abc"))
  (test-assert "opt absent" (regexp-match? '(: "a" (? "b") "c") "ac"))
  (test-assert "nested" (regexp-match? '(: (+ (or "ab" "cd")) "e") "abcdabe")))

(test-group "SRE bounded repetition"
  (test-assert "= exact" (regexp-match? '(: (= 3 "a")) "aaa"))
  (test-assert "= exact fail" (not (regexp-match? '(: (= 3 "a")) "aa")))
  (test-assert ">= at least" (regexp-match? '(: (>= 2 "a")) "aaaa"))
  (test-assert "** range" (regexp-match? '(: (** 2 3 "a")) "aaa"))
  (test-assert "** range fail" (not (regexp-match? '(: bos (** 2 3 "a") eos) "aaaa")))
  (test-assert "** unbounded" (regexp-match? '(: (** 1 #f "a")) "aaaaa")))

(test-group "SRE lazy quantifiers"
  (test-equal "*? minimal" "abc" (match-sub '(: "a" (*? any) "c") "abcabc"))
  (test-equal "lazy **" "a" (match-sub '(: (? ** 1 3 "a")) "aaa"))
  (test-assert "lazy + via (? **)"
    (regexp-match? '(: "a" (? ** 1 #f "b") "c") "abbbc")))

(test-group "SRE character sets"
  (test-assert "char" (regexp-match? '(char #\a) "a"))
  (test-assert "char-range" (regexp-match? '(: (+ (char-range #\a #\c))) "abcc"))
  (test-assert "char-set string" (regexp-match? '(: (+ (char-set "abc"))) "cab"))
  (test-assert "numeric" (regexp-match? '(: (+ numeric)) "x123"))
  (test-assert "whitespace" (regexp-match? '(: "a" whitespace "b") "a b"))
  (test-assert "upper-case" (regexp-match? '(: (+ upper-case)) "aBCd"))
  (test-assert "lower-case" (regexp-match? '(: (+ lower-case)) "AbcD"))
  (test-assert "alpha" (regexp-match? '(: (+ alpha)) "1aB2"))
  (test-assert "alphanumeric" (regexp-match? '(: (+ alphanumeric)) "!a9!"))
  (test-assert "word" (regexp-match? '(: (+ word)) "!a_9!"))
  (test-assert "any matches newline" (regexp-match? '(: "a" any "b") "a\nb"))
  (test-equal "dot vs any"
    '(#t #f)
    (list (regexp-match? '(: "a" any "b") "a\nb")
          (regexp-match? "^a.b$" "a\nb"))))

(test-group "SRE anchors and lookaround"
  (test-assert "bol/eol" (regexp-match? '(: bol "a" eol) "a"))
  (test-assert "bos/eos" (regexp-match? '(: bos "a" eos) "a"))
  (test-assert "wb" (regexp-match? '(: wb "foo" wb) "a foo b"))
  (test-assert "nwb" (regexp-match? '(: nwb "foo") "afood"))
  (test-assert "look" (regexp-match? '(: "a" (look "b")) "ab"))
  (test-assert "neg-look" (regexp-match? '(: "a" (neg-look "b")) "ac"))
  (test-equal "look capture"
    "b" (match-sub '(: "a" (look (group g "b"))) "ab" 'g)))

(test-group "SRE groups and backrefs"
  (test-equal "group" "abc" (match-sub '(group g (: (+ alpha))) "123abc!" 'g))
  (test-equal "backref numeric" "aa"
    (match-sub '(: (group g "a") (backref g)) "aa"))
  (test-equal "backref index" "aa"
    (match-sub '(: (group g "a") (backref 1)) "aa"))
  (test-equal "string/SRE equivalence"
    '("foo" "foo")
    (list (match-sub "(?<w>\\w+)" "  foo bar" 'w)
          (match-sub '(group w (+ word)) "  foo bar" 'w))))

;;; ------------------------------------------------------------------
;;; Errors and limits
;;; ------------------------------------------------------------------

(test-group "parse errors"
  (test-assert "unterminated group"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "(abc")))
  (test-assert "unterminated class"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "[abc")))
  (test-assert "trailing backslash"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "abc\\")))
  (test-assert "bad backreference"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "(a)\\2")))
  (test-assert "unknown named backreference"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "(?<x>a)\\k<y>")))
  (test-assert "invalid repetition range"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "a{3,2}")))
  (test-assert "bad hex escape"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "\\xG0")))
  (test-assert "short hex escape"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "\\x1")))
  (test-assert "unterminated group name"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "(?<nameabc")))
  (test-assert "SRE backreference out of range"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp '(backref 2))))
  (test-assert "SRE backreference negative"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp '(backref -1))))
  (test-assert "unexpected close paren"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp "a)b")))
  (test-assert "bad SRE"
    (guard (e ((regexp-parse-error? e) #t) (else #f))
      (expand-regexp '(frobnicate a))))
  (test-assert "error is regexp-error too"
    (guard (e ((regexp-error? e) #t) (else #f))
      (expand-regexp "[abc"))))

(test-group "conditional patterns"
  (test-assert "participating group selects yes branch"
    (regexp-match? "^(a)?b(?(1)c|d)$" "abc"))
  (test-assert "unset group selects no branch"
    (regexp-match? "^(a)?b(?(1)c|d)$" "bd"))
  (test-assert "wrong conditional branch fails"
    (not (regexp-match? "^(a)?b(?(1)c|d)$" "ab")))
  (test-assert "omitted no branch is empty"
    (regexp-match? "^(a)?b(?(1)c)$" "b"))
  (test-assert "named group condition"
    (regexp-match? "^(?<x>a)?b(?(<x>)c|d)$" "bd"))
  (test-assert "positive assertion condition"
    (and (regexp-match? "^(?(?=a)a|b)$" "a")
         (regexp-match? "^(?(?=a)a|b)$" "b")))
  (test-assert "negative assertion condition"
    (and (regexp-match? "^(?(?!a)b|c)$" "b")
         (not (regexp-match? "^(?(?!a)b|c)$" "c"))
         (not (regexp-match? "^(?(?!a)b|c)$" "a")))))

(test-group "recursion and subroutines"
  (test-assert "numbered balanced-parentheses recursion"
    (regexp-match? "^(\\((?:[^()]|(?1))*\\))$" "(a(b)c)"))
  (test-assert "unbalanced recursion fails"
    (not (regexp-match? "^(\\((?:[^()]|(?1))*\\))$" "(()")))
  (test-assert "deep recursion grows the vector activity stack"
    (regexp-match? "^(\\((?:[^()]|(?1))*\\))$" "((((((((((x))))))))))"))
  (test-equal "subroutine retains its capture" "((x))"
    (match-sub "^(\\((?:[^()]|(?1))*\\))$" "((x))" 1))
  (test-assert "named DEFINE and subroutine call"
    (regexp-match?
     "^(?(DEFINE)(?<pair>\\((?:[^()]|(?&pair))*\\)))(?&pair)$"
     "((x))"))
  (test-assert "DEFINE target group remains unset like PCRE2"
    (not (match-sub
          "^(?(DEFINE)(?<pair>\\((?:[^()]|(?&pair))*\\)))(?&pair)$"
          "((x))" 'pair)))
  (test-assert "recursion condition distinguishes nested call"
    (regexp-match? "^(\\((?1)?(?(R)z|)\\))$" "((z))"))
  (test-assert "recursion condition is false at outermost call"
    (not (regexp-match? "^(\\((?1)?(?(R)z|)\\))$" "(z)")))
  (test-assert "specific group recursion condition"
    (regexp-match? "^(\\((?1)?(?(R1)z|)\\))$" "((z))"))
  (test-assert "specific group recursion condition is false outside"
    (not (regexp-match? "^(\\((?1)?(?(R1)z|)\\))$" "(z)"))))

(test-group "backtracking control verbs"
  (test-assert "FAIL forces the next alternative"
    (regexp-match? "a(*FAIL)b|ac" "ac"))
  (test-assert "ACCEPT bypasses the remaining pattern"
    (regexp-match? "^a(*ACCEPT)b$" "a"))
  (test-assert "PRUNE preserves a successful continuation"
    (regexp-match? "a(*PRUNE)b" "ab"))
  (test-assert "PRUNE discards the current alternative on later failure"
    (not (regexp-match? "^(?:a(*PRUNE)b|ac)" "ac")))
  (test-assert "COMMIT aborts the whole search on later failure"
    (not (regexp-match? "(?:a(*COMMIT)b|ac)" "xac")))
  (test-assert "SKIP advances beyond a viable alternative start"
    (not (regexp-match? "aa(*SKIP)b|aac" "aaac")))
  (test-assert "PRUNE still permits the next start position"
    (regexp-match? "\\Aa(*PRUNE)b|ac" "acxac"))
  (test-assert "SKIP and FAIL compose"
    (not (regexp-match? "(?:aa(*SKIP)(*FAIL)|aac)" "aaac"))))

(test-group "linear-time boolean DFA"
  (test-assert "regular nested alternation matches"
    (regexp-match? "(a|aa)+b|c" "aaaaab"))
  (test-assert "regular nested alternation fails without backtrack limit"
    (parameterize ((regexp-backtrack-limit 1))
      (not (regexp-match? "(a|aa)+b|c" (make-string 30 #\a)))))
  (test-assert "regular nested repetitions fail without backtrack limit"
    (parameterize ((regexp-backtrack-limit 1))
      (not (regexp-match? "(?:(x+x+)+y|z)" (make-string 30 #\x)))))
  (test-assert "regular captures do not affect boolean language"
    (regexp-match? "(a|aa)+" "aaaa"))
  (test-assert "regular lazy quantifiers use the same boolean language"
    (regexp-match? "(a+?)+?b|c" "aaab"))
  (test-assert "empty regular DFA result respects start beyond text"
    (not (regexp-match? "(a*)*b|c" "a" 2))))

(test-group "backtrack limit"
  (test-assert "limit triggers"
    (guard (e ((regexp-backtrack-limit? e) #t) (else #f))
      (parameterize ((regexp-backtrack-limit 100))
        (regexp-match? "(a+)+$" (make-string 30 #\a)))))
  (test-assert "no limit by default (matching)"
    (regexp-match? "(a+)+$" (make-string 20 #\a)))
  (test-assert "no limit by default (small backtrack)"
    (not (regexp-match? "(a+)+$" (string-append (make-string 15 #\a) "b"))))
  (test-equal "missing required character fails before backtracking"
    #f
    (parameterize ((regexp-backtrack-limit 1))
      (regexp-match? "(x+x+)+y" "xxxxz")))
  (test-assert "required character analysis preserves alternation"
    (regexp-match? "(?:(x+x+)+y|z)" "z"))
  (test-equal "missing required string fails before backtracking"
    #f
    (parameterize ((regexp-backtrack-limit 1))
      (regexp-match? "(x+x+)+needle" "xxxxneedl")))
  (test-equal "shared alternation requirement fails before backtracking"
    #f
    (parameterize ((regexp-backtrack-limit 1))
      (regexp-match? "(?:(x+x+)+needle|z+needle)" "zzzneedl")))
  (test-assert "different alternation requirements are not combined"
    (regexp-match? "(?:(x+x+)+foo|z+bar)" "zzzbar"))
  (test-assert "unlimited when #f"
    (parameterize ((regexp-backtrack-limit #f))
      (regexp-match? "a*b" (string-append (make-string 1000 #\a) "b")))))

;;; ------------------------------------------------------------------
;;; Tricky semantics
;;; ------------------------------------------------------------------

(test-group "backtracking semantics"
  (test-assert "classic ordering 1" (regexp-match? "^(a|ab)(c|bcd)$" "abcd"))
  (test-assert "classic ordering 2" (regexp-match? "^(a|ab)(c|bcd)(d?)$" "abcd"))
  (test-equal "greedy gives back"
    "" (match-sub "(a+)(a*)" "aaa" 2))
  (test-equal "greedy gives back more"
    "a" (match-sub "(a+)(a+)c" "aaac" 2))
  (test-assert "ordinary greedy quantifier retains backtracking"
    (regexp-match? "^a+a$" "aaa"))
  (test-assert "nested alt backtrack"
    (regexp-match? "^(a|b|c)+d$" "abcabd"))
  (test-equal "empty loop guard" "ac"
    (match-sub "a()*c" "ac")))

(let ((runner-fail-count (test-runner-fail-count (test-runner-get))))
  (test-end)
  (exit (if (zero? runner-fail-count) 0 1)))
