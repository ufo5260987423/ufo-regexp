# ufo-regexp

Regular expressions for Chez Scheme, managed with [Akku.scm](https://akkuscm.org/).

A pure-Scheme regex engine with backtracking and optional Pike NFA execution,
with two syntax front ends:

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
* optional ordered Pike NFA for capture-free patterns, selected at regexp
  construction time with `regexp-use-nfa` (default `#f`)
* anchor-aware candidate search, BMH skipping with bounded-work KMP fallback,
  and conservative required-string prechecks
* both engines fuse character repetitions with literal terminators; greedy
  repetitions with a disjoint terminator first char avoid backtracking

## Requirements

* Chez Scheme (tested with 10.4.1; executable named `scheme`)
* [Akku.scm](https://akkuscm.org/) (only needed to install the test dependency `chez-srfi`)
* Optional external differential tests: Python 3 and PCRE2 (`libpcre2-8`)

## Layout

```
Akku.manifest           akku package manifest
ufo/regexp.sls          public library (ufo regexp)
ufo/regexp/ast.sls      AST nodes, charsets, conditions
ufo/regexp/parse.sls    string-syntax parser
ufo/regexp/sre.sls      SRE-syntax compiler
ufo/regexp/engine.sls   backtracking engine (compile + search)
ufo/regexp/nfa.sls      optional capture-free ordered Pike NFA
ufo/regexp/static.sls   compile-time matching macros
ufo/regexp/cgen.sls     specialized code generator
ufo/regexp/lexer.sls    lexer generator
tests/test-regexp.sps   runtime test suite
tests/test-static.sps   macro equivalence and regression tests
tests/test-differential.sps
                        generated runtime/macro differential tests
tests/test-nfa.sps      optional NFA differential and regression tests
tests/test_pcre2_differential.py
                        optional PCRE2 differential test
run-tests.sh            Scheme test runner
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

## Optional Pike NFA

For capture-free patterns that may contain nested or ambiguous repetitions,
an ordered Pike NFA can avoid exponential backtracking while preserving the
existing leftmost-biased, greedy/lazy match spans:

```scheme
(define safe-re
  (parameterize ((regexp-use-nfa #t))
    (regexp "(?:a+)+$")))

(regexp-match? safe-re (string-append (make-string 2000 #\a) "b"))
;; => #f, without exponential backtracking
```

The option is read when `regexp` constructs the compiled object and defaults
to `#f`. The NFA accepts literals, `.`, character classes, sequences,
alternation, greedy/lazy and bounded repetitions, and anchors. Patterns with
capturing groups, backreferences, or lookaround automatically use the
backtracking engine. Compile-time `rx-*` macros keep their existing generated
matcher. The NFA is intended for risky patterns, not as a universal replacement:
its ordinary scans currently cost about 2.5–3 times the default engine.

## Compile-time macros (faster)

`(ufo regexp static)` provides `rx-match` / `rx-match?` / `rx-match-at` /
`rx-prefix-match?` / `rx-fold` / `rx-count`: when the pattern is a literal
(string or quoted SRE), specialized
matcher code is generated at macro-expansion time (character classes
become 256-entry bitmaps, quantifiers become tight scan loops). This is
typically 3-5x faster than the runtime engine on scan-heavy patterns;
named groups are supported. Variable patterns transparently fall back
to the runtime engine.

```scheme
(import (rnrs (6)) (ufo regexp static))

(rx-fold "\\d+" (lambda (m n) (+ n 1)) 0 "a1b22c333")  ; compiled at expansion time
(rx-count "\\d+" "a1b22c333")                           ; => 3, no match objects
(rx-prefix-match? "[a-z]+" "123abc" 3)                  ; => #t, no search ahead
(rx-match-at "([a-z]+)" "123abc" 3)                     ; anchored, with captures
(rx-match? pat-var text)                                ; variable pattern: runtime
```

## More compile-time macros

`(ufo regexp static)` also provides:

```scheme
;; named compiled pattern (searcher procedure)
(define-rx digits "\\d+")
(digits "call 12-34" 0)        ; => (7 . #((5 . 7) #f))

;; compiled regexp object, compatible with the ordinary regexp API
(define-static-regexp email-re "([a-z]+)@([a-z]+\\.com)")
(regexp-match-submatch (regexp-match email-re "a@b.com") 1) ; => "a"

;; replacement / split, templates parsed at expansion time
(rx-replace-all "([a-z]+)@([a-z]+)" "a@b c@d" "\\2.\\1")
(rx-split "," "a,b,,c")

;; SRE composition at expansion time (unquote must be quoted)
(rx-match? (rx `(: ,'(: "user" "-") (+ numeric))) "user-1234")

(import (ufo regexp lexer))
;; lexer generator: prioritized rules -> one scanning function
(define-lexer next-token
  (("\\s+")                   'skip)
  (("[0-9]+")                 (string->number lexeme))
  (("[a-zA-Z_][a-zA-Z0-9_]*") (string->symbol lexeme))
  (("=")                      'eq))
(next-token "foo = 42" 0)      ; => (values foo "foo" 3)
```

Code generation specializations: character classes become 256-entry
bitmap constants; `(char|class)+/*/{m,n}` become tight scan loops;
repetitions followed by a literal terminator fuse into one scan
that only enters the continuation where the whole terminator matches;
greedy repetitions with a disjoint terminator first char avoid backtracking;
alternations with disjoint first-char sets compile to a dispatch;
consecutive literal chars fuse into one multi-character check;
boolean and count calls erase captures not read by backreferences; replacement
and split use span-only searchers when possible and retain only captures used
by the template or AST; verified literal candidates skip redundant rematching;
anchored APIs match exactly at the requested position; lexer rules use
per-character bitmasks and contiguous literal rules share a priority-preserving
Trie; patterns provably free of nested unbounded repetition omit the backtrack
step counter entirely.

## Running the tests

```sh
sh run-tests.sh   # runtime, macro, and generated differential suites
```

The Scheme suites currently contain 239 runtime tests, 643 macro tests,
4855 generated differential assertions, and 7532 optional-NFA assertions
(13269 in total). The generated cases use four fixed seeds; regenerate them
after intentionally changing the generator:

```sh
python3 tests/generate_differential.py
```

An additional 640 generated cases can be compared directly with PCRE2:

```sh
python3 tests/test_pcre2_differential.py
# If the dynamic linker cannot find PCRE2:
PCRE2_LIBRARY=/path/to/libpcre2-8.so.0 python3 tests/test_pcre2_differential.py
```

## Differences from PCRE / known limitations

* no lookbehind (`(?<=...)`, `(?<!...)`)
* no possessive quantifiers or atomic groups
* no Unicode property classes (`\p{...}`); `\w \d \s` use ASCII semantics
* backreferences to groups *inside* a negative lookahead can never match
  (the negative branch never captures)
* the default engine is backtracking-based: worst-case time is exponential in
  pathological patterns, mitigated by required-string prechecks and the
  `regexp-backtrack-limit` parameter; the optional NFA covers only the
  capture-free subset described above
* literal-prefix search switches from BMH to KMP after bounded candidate work;
  this makes the prefix search linear, but does not bound backtracking in the
  remainder of a non-literal pattern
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
