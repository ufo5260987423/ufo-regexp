#!/usr/bin/env python3
"""Python re benchmark driver. Prints: name <tab> seconds"""
import re, time, sys

def bench(name, thunk, rounds=7, expected=None):
    result = thunk()  # warmup and fixture validation
    if expected is not None and result != expected:
        raise AssertionError(f"{name}: got {result!r}, expected {expected!r}")
    best = float('inf')
    for _ in range(rounds):
        t0 = time.perf_counter()
        thunk()
        best = min(best, time.perf_counter() - t0)
    print(f"{name}\t{best:.6f}")

words = ("the quick brown fox jumps over lazy dog alpha beta gamma "
         "delta epsilon zeta ").split()
words = (words * 1440)[:20000]
words_text = "\n".join(" ".join(words[i:i+12]) for i in range(0, len(words), 12))

digits_text = "".join(f"{i*37};" for i in range(8000))

haystack = "x" * 50000 + "needle" + "x" * 50000

nested_words = "user@example.com " * 3000
reversed_words = nested_words[::-1]

ref_text = "word word " * 2000

def group_spans(text):
    count = 0
    spans = 0
    for m in re.finditer(r"([a-z]+)@([a-z]+\.com)", text):
        count += 1
        spans += m.end(1) - m.start(1)
    return count, spans

bench("lit-anchor",
      lambda: re.search(r"^abcdefghijklmnopqrstuvwxyz0123456789$", words_text, re.M))

bench("lit-search",
      lambda: re.search("needle", haystack))

bench("cls-digits",
      lambda: sum(1 for _ in re.finditer(r"\d+", digits_text)), expected=8000)

bench("cls-words",
      lambda: sum(1 for _ in re.finditer(r"[a-z]+", words_text)), expected=20000)

bench("group-extract", lambda: group_spans(nested_words), expected=(3000, 12000))
bench("group-miss", lambda: group_spans(reversed_words), expected=(0, 0))

bench("quant-nested-match",
      lambda: re.match(r"^(a+)+$", "a" * 500))

bench("quant-nested-big",
      lambda: re.match(r"^(a+)+$", "a" * 1000))

bench("look-ahead",
      lambda: sum(1 for _ in re.finditer(r"user(?=@)", nested_words)), expected=3000)

bench("backref",
      lambda: sum(1 for _ in re.finditer(r"(\w+) \1", ref_text)), expected=2000)

bench("backref-anchored",
      lambda: re.match(r"^(\w+) \1$", "repeat repeat"))

bench("cat-backtrack",
      lambda: re.match(r"(x+x+)+y", "x" * 22 + "z"), rounds=3)
