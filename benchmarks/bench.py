#!/usr/bin/env python3
"""Python re benchmark driver. Prints: name <tab> seconds"""
import re, time, sys

def bench(name, thunk, rounds=7):
    thunk()  # warmup
    best = float('inf')
    for _ in range(rounds):
        t0 = time.perf_counter()
        thunk()
        best = min(best, time.perf_counter() - t0)
    print(f"{name}\t{best:.6f}")

words = ("the quick brown fox jumps over lazy dog alpha beta gamma "
         "delta epsilon zeta ").split() * 1540
words_text = "\n".join(" ".join(words[i:i+12]) for i in range(0, len(words), 12))

digits_text = "".join(f"{i*37};" for i in range(8000))

haystack = "x" * 50000 + "needle" + "x" * 50000

nested_words = "user@example.com " * 3000

ref_text = "word word " * 2000

bench("lit-anchor",
      lambda: re.search(r"^abcdefghijklmnopqrstuvwxyz0123456789$", words_text, re.M))

bench("lit-search",
      lambda: re.search("needle", haystack))

bench("cls-digits",
      lambda: sum(1 for _ in re.finditer(r"\d+", digits_text)))

bench("cls-words",
      lambda: sum(1 for _ in re.finditer(r"[a-z]+", words_text)))

bench("group-extract",
      lambda: sum(1 for m in re.finditer(r"([a-z]+)@([a-z]+\.com)", nested_words)))

bench("quant-nested-match",
      lambda: re.match(r"^(a+)+$", "a" * 500))

bench("quant-nested-big",
      lambda: re.match(r"^(a+)+$", "a" * 1000))

bench("look-ahead",
      lambda: sum(1 for _ in re.finditer(r"user(?=@)", nested_words)))

bench("backref",
      lambda: sum(1 for _ in re.finditer(r"(\w+) \1", ref_text)))

bench("backref-anchored",
      lambda: re.match(r"^(\w+) \1$", "repeat repeat"))

bench("cat-backtrack",
      lambda: re.match(r"(x+x+)+y", "x" * 22 + "z"), rounds=3)
