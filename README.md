# ufo-regexp

Macro-compiled regular expressions for Chez Scheme, managed with [Akku.scm](https://akkuscm.org/).

This is a **macro-only** pure-Scheme implementation. Both supported syntaxes are parsed during macro expansion and compiled into specialized Scheme matcher code. There is no runtime CPS compiler, Pike NFA, interpreter, or dynamic-pattern fallback.

## Features

* PCRE-like string syntax and SRE s-expression syntax (SRFI-115 style)
* literals, `.`, alternation, and Unicode characters
* character classes and `\d \D \w \W \s \S`, `\xHH`, `\uHHHH`
* Unicode 15.1 general categories, scripts, and binary properties via `\p{...}` / `\P{...}`
* greedy, lazy, bounded, and possessive quantifiers, plus atomic groups
* capturing, non-capturing, and named groups
* backreferences, zero-width lookahead, and fixed-width lookbehind
* group/assertion conditionals, numbered/named recursion, and `DEFINE` subroutines
* `FAIL`, `ACCEPT`, `PRUNE`, `COMMIT`, and `SKIP` backtracking controls
* inline/scoped `i`, `m`, `s`, and `x` options with Unicode simple case folding
* `^ $ \b \B \A \z \Z` anchors
* match, replace, replace-all, split, fold, and count APIs
* static `regexp-obj` values usable with the ordinary accessors
* macro-generated anchored matchers and prioritized lexer rules
* character-class bitmaps, scan loops, literal-prefix BMH with KMP fallback, adaptive required-string prechecks, capture-liveness analysis, and literal-rule Tries
* expansion-time DFA determinization for eligible regular boolean queries
* caseless literal BMH with KMP fallback and static Unicode case-fold tables
* operation-scoped match workspaces and flat capture offset vectors with -1 for unset groups
* capture undo logs, lightweight pre-saving for small atomic groups, and direct single-character case-fold lookup
* conditional recursion-state tracking with vector activity stacks
* shared generated matchers and reduced generated-code size
* match-object-free fold specialization, cross-group possessive repetition, and streaming replace-all output
* `regexp-backtrack-limit` for generated backtracking code (default 10 000 000 steps; `#f` disables it)

## Requirements

* Chez Scheme (tested with 10.4.1; executable named `scheme`)
* [Akku.scm](https://akkuscm.org/) for the `chez-srfi` dependency
* Optional external differential tests: Python 3 and PCRE2 (`libpcre2-8`)

## Basic usage

Literal calls to the ordinary API are macro-expanded into specialized matchers:

```scheme
(import (rnrs (6)) (ufo regexp))

(regexp-match-submatch (regexp-match "(?<user>\\w+)@(?<host>\\w+)"
                                     "mail bob@example")
                       'host)
;; => "example"

(regexp-fold "\\d+" (lambda (m n) (+ n 1)) 0 "a1b22c333")
;; => 3
```

A compiled object can be created once and passed as an ordinary Scheme value:

```scheme
(define email-re (regexp "(?<user>\\w+)@(?<host>\\w+)"))

(regexp-match-submatch (regexp-match email-re "bob@example") 'host)
;; => "example"
```

`regexp` is now a macro, not a runtime pattern compiler. Existing `regexp-obj` values remain first-class and `regexp` is idempotent on them.

## Dynamic patterns are rejected

A pattern must be visible as a string, character, or quoted SRE literal during macro expansion. This no longer works:

```scheme
(define pattern (read-line))
(regexp-match? pattern text)
;; assertion: dynamic patterns are unsupported
```

The same restriction applies to `rx-*` with a variable pattern. There is no alternate runtime engine hidden behind these errors.

## Compile-time macros

`(ufo regexp static)` provides the explicit `rx-*` interface:

```scheme
(import (rnrs (6)) (ufo regexp static))

(rx-fold "\\d+" (lambda (m n) (+ n 1)) 0 "a1b22c333")
(rx-count "\\d+" "a1b22c333")
(rx-prefix-match? "[a-z]+" "123abc" 3)
(rx-match-at "([a-z]+)" "123abc" 3)

(define-rx digits "\\d+")
(digits "call 12-34" 0) ; => (7 . #((5 . 7) #f))

(define-static-regexp email-re "([a-z]+)@([a-z]+\\.com)")
(regexp-match-submatch (regexp-match email-re "a@b.com") 1)
;; => "a"
```

`rx-match?` uses a result-only matcher and erases captures that are not read by backreferences. `rx-count` uses a span-only matcher. Replacement and split keep only captures required by the template or AST and use span results when possible.

Replacement, split, and SRE composition are also handled during expansion:

```scheme
(rx-replace-all "([a-z]+)@([a-z]+)" "a@b c@d" "\\2.\\1")
(rx-split "," "a,b,,c")
(rx-match? (rx `(: ,'(: "user" "-") (+ numeric))) "user-1234")
```

Inline options can change the rest of the current group or use a scoped body:

```scheme
(regexp-match? "(?i:hello)\\s+world" "Hello world") ; => #t
(regexp-match? "(?s)a.c" "a\nc")                    ; => #t
(regexp-match? "(?x)a \\s+ b # comment\n" "a b")   ; => #t
(regexp-match? "(?<=foo)bar" "foobar")              ; => #t
(regexp-match? "\\p{Script=Greek}+" "αΩ")          ; => #t
(regexp-match? "^(\\((?:[^()]|(?1))*\\))$" "(a(b)c)") ; => #t
```

The historical default keeps `^` and `$` in multiline mode; use `(?-m)` for PCRE's single-line behavior. Lookbehind alternatives must currently have the same fixed width. Unicode property data is generated from Unicode 15.1.0 and compiled into the library; no external data files are read at runtime.

## Lexer generation

```scheme
(import (ufo regexp lexer))

(define-lexer next-token
  (("\\s+")                   'skip)
  (("[0-9]+")                 (string->number lexeme))
  (("[a-zA-Z_][a-zA-Z0-9_]*") (string->symbol lexeme))
  (("=")                      'eq))

(next-token "foo = 42" 0) ; => (values foo "foo" 3)
```

Rules retain source-order priority. Per-character bitmasks skip impossible rules, and contiguous literal rules share a Trie without changing that priority.

## How compilation works

```text
PCRE string / SRE
  -> AST during macro expansion
  -> specialized Scheme datum
  -> Chez macro expansion, cp0/cptypes, and later compiler passes
  -> native matcher code
```

Character classes become bitmap constants, repetitions become scan loops, capture indices and literal lengths become constants, and verified literal candidates avoid redundant rematching. Large Unicode classes use sorted-range binary search. Capture spans are stored as flat start/end offsets. Small atomic groups save captures directly, while larger or recursive groups restore them through an undo log. Generated code uses the same Chez optimization pipeline as ordinary Scheme code.

For boolean queries with complex backtracking, a regular subset without anchors, lookaround, backreferences, or atomic groups can instead be determinized during macro expansion. The resulting DFA is emitted as native Scheme branches. There is no runtime NFA simulation or pattern compilation; oversized automata and unsupported nodes fall back to the ordinary generated matcher.

## Layout

```
Akku.manifest                 package manifest
ufo/regexp.sls                public macro-only API
ufo/regexp/ast.sls            AST nodes, charsets, and conditions
ufo/regexp/parse.sls          string-syntax parser
ufo/regexp/sre.sls            SRE-syntax compiler
ufo/regexp/engine.sls         shared records and analysis helpers
ufo/regexp/dfa.sls            expansion-time DFA construction
ufo/regexp/unicode.sls        Unicode property lookup
ufo/regexp/unicode-data.sls   generated Unicode 15.1 tables
ufo/regexp/static.sls         explicit compile-time macros
ufo/regexp/cgen.sls           specialized code generator
ufo/regexp/lexer.sls          lexer generator
tests/test-regexp.sps         public macro API tests
tests/test-static.sps         macro equivalence and regression tests
tests/test-differential.sps   generated differential tests
tests/test_pcre2_differential.py  optional independent PCRE2 differential test
tools/generate_unicode_data.py  regenerate the checked-in Unicode tables
```

## Running the tests

```sh
sh run-tests.sh
```

The suites contain 348 public API tests, 692 macro tests, and 5084 generated assertions: 6124 in total. An additional 726 full-match cases and 726 boolean cases are checked directly against PCRE2:

```sh
python3 tests/test_pcre2_differential.py
# If necessary:
PCRE2_LIBRARY=/path/to/libpcre2-8.so.0 python3 tests/test_pcre2_differential.py
```

## Differences from PCRE / known limitations

* no runtime patterns, runtime compiler, interpreter, or runtime NFA simulation
* lookbehind requires fixed-width bodies, with equal-width alternatives
* `\w \d \s` retain ASCII semantics; Unicode properties are available explicitly through `\p{...}`; grapheme-cluster matching (`\X`) is not implemented
* caseless matching uses simple case folding, not multi-character folds
* backreferences inside negative lookaheads cannot participate
* full match/capture paths can still take exponential time on pathological patterns; required-string prechecks, eligible boolean DFAs, and `regexp-backtrack-limit` mitigate but do not remove every such case
* the DFA path covers eligible boolean queries only, not capture spans, leftmost-first replacement, or patterns with assertions
* relative subroutine references, callouts, `MARK`, `THEN`, and non-atomic assertions are not implemented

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
(+ sre...)                         1+ repetitions
(? sre...) (?? sre...)             0 or 1
(= n sre...)                       exactly n times
(>= n sre...)                      at least n times
(** m n sre...)                    m..n times (n may be #f)
(? ** m n sre...)                  lazy m..n times
(char c) (char-range a b) (char-set "abc")
(group name sre...)                named capture
(look sre...) (neg-look sre...)    lookahead
(look-behind sre...)               fixed-width lookbehind
(neg-look-behind sre...)           negative fixed-width lookbehind
(atomic sre...)                    atomic group
(backref name-or-index)            backreference
```

## License

MIT
