#!/usr/bin/env python3
import json
import random
from pathlib import Path

SEEDS = (20261123, 20261124, 20261125, 20261126)
PATTERN_COUNT = 80
MAX_UNICODE = chr(0x10FFFF)
DIRECTED_TEXTS = [
    "", "a", "b", "c", "ab", "ba", "abc", "aaab", "abab", "a1",
    "12", "a b", "foo", "foo foo", "\n", "a\nb", "abc\n", "0",
]


class PatternGenerator:
    def __init__(self, seed):
        self.random = random.Random(seed)
        self.name_index = 0

    def atom(self):
        return self.random.choice([
            "a", "b", "c", "0", "1", ".", "[ab]", "[^a]", "[a-c]",
            r"\d", r"\w", r"\s", r"\D", r"\W", r"\S", r"\.", "-",
        ])

    def capture_free(self, depth=0):
        if depth <= 0:
            return self.atom()
        choice = self.random.choice(["atom", "sequence", "alternation", "repeat"])
        if choice == "atom":
            return self.atom()
        if choice == "sequence":
            return "(?:" + self.sequence(depth - 1, capture_free=True) + ")"
        if choice == "alternation":
            return "(?:" + self.capture_free(depth - 1) + "|" + self.capture_free(depth - 1) + ")"
        return self.repeat(depth - 1, capture_free=True)

    def repeat(self, depth, capture_free=False):
        if self.random.random() < 0.7:
            base = self.atom()
        else:
            make = self.capture_free if capture_free else self.node
            base = "(?:" + make(depth) + ")"
        quantifier = self.random.choice([
            "*", "+", "?", "*?", "+?", "??", "{0,2}", "{1,3}", "{2}",
            "{1,2}?", "{2,}",
        ])
        return base + quantifier

    def sequence(self, depth, capture_free=False):
        make = self.capture_free if capture_free else self.node
        return "".join(make(depth) for _ in range(self.random.randint(2, 3)))

    def node(self, depth=0):
        if depth <= 0:
            return self.atom()
        choice = self.random.choice([
            "atom", "sequence", "alternation", "group", "named", "look", "repeat",
        ])
        if choice == "atom":
            return self.atom()
        if choice == "sequence":
            return self.sequence(depth - 1)
        if choice == "alternation":
            return "(?:" + self.node(depth - 1) + "|" + self.node(depth - 1) + ")"
        if choice in ("group", "named"):
            if choice == "named":
                self.name_index += 1
                prefix = "(?<g%d>" % self.name_index
            else:
                prefix = "("
            return prefix + self.node(depth - 1) + ")"
        if choice == "look":
            assertion = self.random.choice(["?=", "?!"])
            return "(" + assertion + self.capture_free(depth - 1) + ")"
        return self.repeat(depth - 1)

    def backreference(self):
        body = self.capture_free(1)
        suffix = self.capture_free(1) if self.random.random() < 0.5 else ""
        if self.random.random() < 0.5:
            self.name_index += 1
            name = "g%d" % self.name_index
            return "(?<" + name + ">" + body + ")" + self.random.choice(["", "?", "+"]) + "\\k<" + name + ">" + suffix
        return "(" + body + ")" + self.random.choice(["", "?", "+"]) + r"(?:\1)" + suffix

    def pattern(self, index):
        if index % 8 == 0:
            value = self.backreference()
        else:
            value = self.node(2)
        if self.random.random() < 0.18:
            value = self.random.choice(["^", r"\A", r"\b"]) + value
        if self.random.random() < 0.18:
            value += self.random.choice(["$", r"\z", r"\b"])
        return value


def generate_cases(seeds=SEEDS, count=PATTERN_COUNT):
    if isinstance(seeds, int):
        seeds = (seeds,)
    cases = []
    for seed in seeds:
        generator = PatternGenerator(seed)
        for index in range(count):
            pattern = generator.pattern(index)
            directed = DIRECTED_TEXTS[index % len(DIRECTED_TEXTS)]
            random_text = "".join(
                generator.random.choice("abc012 _\n")
                for _ in range(generator.random.randint(0, 10))
            )
            cases.append((pattern, directed))
            cases.append((pattern, random_text))
    return cases


FEATURE_CASES = [
    ("(?<=foo)bar", "foobar"),
    ("(?<=foo)bar", "fobar"),
    ("(?<!foo)bar", "xxbar"),
    ("(?<!foo)bar", "foobar"),
    ("(?<=a(b))c", "abc"),
    ("(?i:ab)c", "ABc"),
    ("(?i:ab)c", "ABC"),
    ("^(?i)(ab)\\1$", "abAB"),
    ("(?s)a.c", "a\nc"),
    ("(?-m)^b", "a\nb"),
    ("(?x) a \\s+ b # comment\n", "a b"),
    ("b\\Z", "a\nb\n"),
    ("\\p{L}+", "日abc"),
    ("\\p{Script=Greek}+", "αΩ"),
    ("\\P{L}+", "123"),
    ("\\p{Emoji}", "🙂"),
    ("(a|aa)+b|c", "aaaaab"),
    ("(a|aa)+b|c", "aaaa"),
    ("^(a)?b(?(1)c|d)$", "abc"),
    ("^(a)?b(?(1)c|d)$", "bd"),
    ("^(\\((?:[^()]|(?1))*\\))$", "(a(b)c)"),
    ("^(\\((?:[^()]|(?1))*\\))$", "(()"),
    ("^(?(DEFINE)(?<pair>\\((?:[^()]|(?&pair))*\\)))(?&pair)$", "((x))"),
    ("^(\\((?1)?(?(R)z|)\\))$", "((z))"),
    ("^a(*ACCEPT)b$", "a"),
    ("^(?:a(*PRUNE)b|ac)", "ac"),
    ("(?:a(*COMMIT)b|ac)", "xac"),
    ("aa(*SKIP)b|aac", "aaac"),
    ("(?:aa(*SKIP)(*FAIL)|aac)", "aaac"),
]


UNICODE_CASES = [
    ("日本", "你好日本世界"),
    ("日+", "日日日"),
    ("(日本|世界)", "世界和平"),
    ("[日本]+", "日本日"),
    ("[^日本]+", "abc"),
    ("[^日本]+", "🙂🙂"),
    ("\\D+", "日"),
    ("\\W+", "🙂"),
    ("\\S+", "日"),
    ("[^a]+", "日本"),
    ("(?<字>.)\\k<字>", "日日"),
    ("(?:🙂|日)", "x🙂"),
    ("🙂{1,2}?", "🙂🙂"),
    ("(🙂)?\\1", ""),
    ("(🙂)?\\1", "🙂🙂"),
    ("(?:.|" + MAX_UNICODE + ")", MAX_UNICODE),
    (MAX_UNICODE + "{1,2}?", MAX_UNICODE * 2),
    ("[a-" + MAX_UNICODE + "b]", "b"),
    ("(?<词>日本)\\k<词>", "日本日本"),
]


def scheme_string(value):
    return json.dumps(value, ensure_ascii=False)


HEADER = r'''#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Generated by tests/generate_differential.py; keep the seeds stable.
;; SPDX-License-Identifier: MIT
#!r6rs

(import (rnrs (6)) (only (chezscheme) format) (srfi :64 testing)
        (ufo regexp) (ufo regexp static))

(test-begin "ufo-regexp deterministic differential")

(define-syntax check-one
  (lambda (stx)
    (syntax-case stx ()
      ((_ pat text)
       #'(let* ((tag (format #f "~s on ~s" 'pat 'text))
                (a (regexp-match 'pat 'text))
                (b (rx-match 'pat 'text)))
           (test-equal (string-append "match? " tag)
             (and a #t) (and b #t))
           (when (and a b)
             (test-equal (string-append "spans " tag)
               (list (regexp-match-start a) (regexp-match-end a))
               (list (regexp-match-start b) (regexp-match-end b)))
             (test-equal (string-append "count " tag)
               (regexp-match-count a) (regexp-match-count b))
             (test-equal (string-append "names " tag)
               (regexp-match-names a) (regexp-match-names b))
             (let loop ((i 0))
               (when (< i (regexp-match-count a))
                 (test-equal (format #f "group ~a ~a" i tag)
                   (regexp-match-submatch a i)
                   (regexp-match-submatch b i))
                 (loop (+ i 1)))))
           (test-equal (string-append "fold " tag)
             (regexp-fold 'pat (lambda (m n) (+ n 1)) 0 'text)
             (rx-fold 'pat (lambda (m n) (+ n 1)) 0 'text))
           (test-equal (string-append "replace " tag)
             (regexp-replace 'pat 'text "X")
             (rx-replace 'pat 'text "X"))
           (test-equal (string-append "replace-all " tag)
             (regexp-replace-all 'pat 'text "X")
             (rx-replace-all 'pat 'text "X"))
           (test-equal (string-append "split " tag)
             (regexp-split 'pat 'text)
             (rx-split 'pat 'text)))))))

(define-syntax check-all
  (lambda (stx)
    (syntax-case stx ()
      ((_ (pat text) ...)
       #'(begin (check-one pat text) ...)))))

(check-all
'''

FOOTER = r''')

(let ((runner-fail-count (test-runner-fail-count (test-runner-get))))
  (test-end)
  (exit (if (zero? runner-fail-count) 0 1)))
'''


def render(cases):
    rows = "".join(
        "  (%s %s)\n" % (scheme_string(pattern), scheme_string(text))
        for pattern, text in cases
    )
    return HEADER + rows + FOOTER


def main():
    output = Path(__file__).with_name("test-differential.sps")
    output.write_text(render(generate_cases() + UNICODE_CASES + FEATURE_CASES), encoding="utf-8")


if __name__ == "__main__":
    main()
