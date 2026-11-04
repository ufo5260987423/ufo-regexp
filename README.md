# ufo-regexp

Regular expressions for Chez Scheme, managed with [Akku.scm](https://akkuscm.org/).

A pure-Scheme backtracking regex engine with two syntax front ends:

* a **PCRE-like string syntax**: `"a(b+|c)*\\d{2,4}"`
* an **SRE s-expression syntax** (SRFI-115 style): `'(: "a" (+ (or "b" "c")) (** 2 4 numeric))`

Both compile to the same AST and share one matching engine.

## Features

* literals, `.` (any char except newline), alternation `|`
* character classes `[a-z]`, `[^...]`, escapes `\d \D \w \W \s \S`, `\xHH`, `\uHHHH`
* quantifiers `* + ?`, bounded `{m} {m,} {m,n}`, and lazy variants `*? +? ?? {m,n}?`
* capturing groups `(...)`, non-capturing `(?:...)`, named groups `(?<name>...)`
* backreferences `\1` … `\9` and `\k<name>` (unset groups match the empty string)
* lookahead `(?=...)` and `(?!...)` (zero-width; captures inside positive
  lookaheads are kept, and backtracking can re-enter a lookahead)
* anchors `^ $ \b \B \A \z`
* Unicode literals (strings are matched by character)
* match API: `regexp-match`, `regexp-match?`, `regexp-match-start/end`,
  `regexp-match-submatch`, `regexp-match-names`, `regexp-match-count`
* text API: `regexp-replace`, `regexp-replace-all` (string templates with
  `\0 \1..\9 \k<name> \\`, or procedures), `regexp-split`, `regexp-fold`
* conditions: `&regexp-parse-error`, `&regexp-backtrack-limit`
* backtracking is bounded by the `regexp-backtrack-limit` parameter
  (default 10 000 000 steps; `#f` disables) to guard against catastrophic
  backtracking

## Requirements

* Chez Scheme (tested with 10.4.1; executable named `scheme`)
* [Akku.scm](https://akkuscm.org/) (only needed to install the test dependency `chez-srfi`)

## Layout

```
Akku.manifest           akku package manifest
ufo/regexp.sls          public library (ufo regexp)
ufo/regexp/ast.sls      AST nodes, charsets, conditions
ufo/regexp/parse.sls    string-syntax parser
ufo/regexp/sre.sls      SRE-syntax compiler
ufo/regexp/engine.sls   backtracking engine (compile + search)
tests/test-regexp.sps   srfi-64 test suite
run-tests.sh            test runner
```

## Usage

```scheme
(import (rnrs (6)) (ufo regexp))

;; compile once, match many
(define re (regexp "(?<user>\\w+)@(?<host>\\w+)"))

(regexp-match-submatch (regexp-match re "mail me at bob@example !") 'host)
;; => "example"

(regexp-replace-all re "bob@x and alice@y" "\\k<host>.\\k<user>")
;; => "x.bob and y.alice"

(regexp-split "\\s+" " the quick  brown ")
;; => ("" "the" "quick" "brown" "")

;; SRE syntax
(regexp-match '(: (group n (+ numeric)) "-" (group m (+ numeric)))
              "call 12-34 now")
```

## Running the tests

```sh
sh run-tests.sh
```

## Differences from PCRE / known limitations

* no lookbehind (`(?<=...)`, `(?<!...)`)
* no possessive quantifiers or atomic groups
* no Unicode property classes (`\p{...}`); `\w \d \s` use ASCII semantics
* backreferences to groups *inside* a negative lookahead can never match
  (the negative branch never captures)
* the engine is backtracking-based: worst-case time is exponential in pathological
  patterns, mitigated by the `regexp-backtrack-limit` parameter
* in `regexp-split`, zero-length matches are not treated as delimiters

## SRE syntax summary

```
string, char                       literal
any                                any character (including newline)
numeric whitespace upper-case
lower-case alpha alphabetic
alphanumeric word                  predefined classes
bol eol bos eos wb nwb             anchors
(: sre...)  (seq sre...)           sequence
(or sre...)                        alternation
(* sre...) (*? sre...)             0+ repetitions (greedy/lazy)
(+ sre...)                         1+ repetitions (lazy: (? ** 1 #f ...))
(? sre...) (?? sre...)             0 or 1
(= n sre...)                       exactly n times
(>= n sre...)                      at least n times
(** m n sre...)                    m..n times (n may be #f)
(? ** m n sre...)                  lazy m..n times
(char c) (char-range a b) (char-set "abc")
(group name sre...)                named capture
(look sre...) (neg-look sre...)    lookahead
(backref name-or-index)
```

## License

MIT
