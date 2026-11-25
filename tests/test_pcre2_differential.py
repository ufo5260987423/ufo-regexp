#!/usr/bin/env python3
import ctypes
import ctypes.util
import os
from pathlib import Path
import subprocess
import sys
import tempfile

from generate_differential import generate_cases, scheme_string

ROOT = Path(__file__).resolve().parent.parent
PCRE2_MULTILINE = 0x00000400
PCRE2_MATCH_UNSET_BACKREF = 0x00000200
PCRE2_UTF = 0x00080000
PCRE2_ERROR_NOMATCH = -1

DIRECTED_CASES = [
    ("^(?>a|ab)c$", "abc"),
    ("^(?:a|ab)c$", "abc"),
    ("^a++a$", "aaa"),
    ("^a+a$", "aaa"),
    ("^a{1,2}+a$", "aa"),
    ("^a{1,2}a$", "aa"),
    ("^(?:(?>a(b))c|ab)$", "ab"),
    ("^(?>a(b))\\1$", "abb"),
    ("^(?:(?>a(?>b(c))d|ab))e$", "abe"),
    ("^(?>a(b)(c)(d)(e)(f)(g)(h))\\6\\5\\4\\3\\2\\1$", "abcdefghgfedcb"),
    ("^(\\((?:[^()]|(?1))*\\))$", "((((((((((x))))))))))"),
    ("(?<=foo)bar", "foobar"),
    ("(?<=foo)bar", "fobar"),
    ("(?<!foo)bar", "xxbar"),
    ("(?<!foo)bar", "foobar"),
    ("(?<!a)b", "b"),
    ("(?<=ab|cd)x", "xxcdx"),
    ("(?<=a{2})b", "aab"),
    ("(?<=a(b))c", "abc"),
    ("(?<=(a))\\1", "aa"),
    ("b\\Z", "a\nb\n"),
    ("b\\z", "a\nb\n"),
    ("(?i)abc", "xxAbC"),
    ("(?i:ab)c", "ABc"),
    ("(?i:ab)c", "ABC"),
    ("(?i:ab(?-i:cd))", "ABcd"),
    ("^(?i)[^a]+$", "A"),
    ("^(?i)(ab)\\1$", "abAB"),
    ("^(?i)(?<x>ab)\\k<x>$", "abAB"),
    ("^(?i:(ab))\\1$", "abAB"),
    ("(?s)a.c", "a\nc"),
    ("(?-m)^b", "a\nb"),
    ("(?-m)b$", "a\nb\nc"),
    ("(?-m)b$", "a\nb\n"),
    ("(?x) a \\s+ b # comment\n", "a b"),
    ("(?x)a\\#b", "a#b"),
    ("^(?x)[ a]+$", " a"),
    ("\\p{L}+", "日abc"),
    ("\\pL+", "日abc"),
    ("\\p{Lu}+", "ABC"),
    ("\\p{Script=Greek}+", "αΩ"),
    ("\\p{sc=Greek}+", "αΩ"),
    ("\\p{Han}+", "日本"),
    ("\\P{L}+", "123"),
    ("\\P{L}+", "abc"),
    ("^[\\p{Greek}\\p{Nd}]+$", "αΩ12"),
    ("^[^\\p{L}]+$", "123"),
    ("\\p{Alphabetic}+", "日abc"),
    ("\\p{White_Space}", " "),
    ("\\p{Emoji}", "🙂"),
    ("\\p{Extended_Pictographic}", "🙂"),
    ("^(?i)\\p{Lu}+$", "abc"),
    ("^(?i)σ$", "ς"),
    ("^(a)?b(?(1)c|d)$", "abc"),
    ("^(a)?b(?(1)c|d)$", "bd"),
    ("^(a)?b(?(1)c|d)$", "ab"),
    ("^(a)?b(?(1)c)$", "b"),
    ("^(?<x>a)?b(?(<x>)c|d)$", "bd"),
    ("^(?(?=a)a|b)$", "a"),
    ("^(?(?=a)a|b)$", "b"),
    ("^(?(?!a)b|c)$", "b"),
    ("^(?(?!a)b|c)$", "c"),
    ("^(?(?!a)b|c)$", "a"),
    ("^(\\((?:[^()]|(?1))*\\))$", "(a(b)c)"),
    ("^(\\((?:[^()]|(?1))*\\))$", "(()"),
    ("^(\\((?:[^()]|(?1))*\\))$", "((x))"),
    ("^(?(DEFINE)(?<pair>\\((?:[^()]|(?&pair))*\\)))(?&pair)$", "((x))"),
    ("^(\\((?1)?(?(R)z|)\\))$", "((z))"),
    ("^(\\((?1)?(?(R)z|)\\))$", "(z)"),
    ("^(\\((?1)?(?(R1)z|)\\))$", "((z))"),
    ("^(\\((?1)?(?(R1)z|)\\))$", "(z)"),
    ("a(*FAIL)b|ac", "ac"),
    ("^a(*ACCEPT)b$", "a"),
    ("a(*PRUNE)b", "ab"),
    ("^(?:a(*PRUNE)b|ac)", "ac"),
    ("(?:a(*COMMIT)b|ac)", "xac"),
    ("aa(*SKIP)b|aac", "aaac"),
    ("aa(*PRUNE)b|aac", "aaac"),
    ("\\Aa(*PRUNE)b|ac", "acxac"),
    ("(?:aa(*SKIP)(*FAIL)|aac)", "aaac"),
    ("(?i)needle", "xxNeEdLe"),
    ("(?i)needle", "xxNeEdLf"),
    ("(?i)abcaa", "aaaaaaaaaaABcAa"),
    ("(?i)abcaa", "aaaaaaaaaaABcAb"),
    ("(a|aa)+b|c", "aaaaab"),
    ("(a|aa)+b|c", "aaaa"),
]


def load_pcre2():
    candidates = [
        os.environ.get("PCRE2_LIBRARY"),
        ctypes.util.find_library("pcre2-8"),
        "libpcre2-8.so.0",
        "libpcre2-8.so",
        "libpcre2-8.dylib",
    ]
    for candidate in candidates:
        if not candidate:
            continue
        try:
            return ctypes.CDLL(candidate)
        except OSError:
            pass
    raise RuntimeError("PCRE2 not found; set PCRE2_LIBRARY to libpcre2-8")


class Pcre2:
    def __init__(self):
        self.lib = load_pcre2()
        self.lib.pcre2_compile_8.restype = ctypes.c_void_p
        self.lib.pcre2_compile_8.argtypes = [
            ctypes.c_char_p, ctypes.c_size_t, ctypes.c_uint32,
            ctypes.POINTER(ctypes.c_int), ctypes.POINTER(ctypes.c_size_t),
            ctypes.c_void_p,
        ]
        self.lib.pcre2_code_free_8.argtypes = [ctypes.c_void_p]
        self.lib.pcre2_match_data_create_from_pattern_8.restype = ctypes.c_void_p
        self.lib.pcre2_match_data_create_from_pattern_8.argtypes = [
            ctypes.c_void_p, ctypes.c_void_p,
        ]
        self.lib.pcre2_match_data_free_8.argtypes = [ctypes.c_void_p]
        self.lib.pcre2_match_8.restype = ctypes.c_int
        self.lib.pcre2_match_8.argtypes = [
            ctypes.c_void_p, ctypes.c_char_p, ctypes.c_size_t, ctypes.c_size_t,
            ctypes.c_uint32, ctypes.c_void_p, ctypes.c_void_p,
        ]
        self.lib.pcre2_get_ovector_count_8.restype = ctypes.c_uint32
        self.lib.pcre2_get_ovector_count_8.argtypes = [ctypes.c_void_p]
        self.lib.pcre2_get_ovector_pointer_8.restype = ctypes.POINTER(ctypes.c_size_t)
        self.lib.pcre2_get_ovector_pointer_8.argtypes = [ctypes.c_void_p]

    def match(self, pattern, text):
        unicode_mode = any(ord(c) > 127 for c in pattern + text)
        pattern_bytes = pattern.encode("utf-8" if unicode_mode else "ascii")
        text_bytes = text.encode("utf-8" if unicode_mode else "ascii")
        error = ctypes.c_int()
        error_offset = ctypes.c_size_t()
        code = self.lib.pcre2_compile_8(
            pattern_bytes, len(pattern_bytes),
            PCRE2_MULTILINE | PCRE2_MATCH_UNSET_BACKREF |
            (PCRE2_UTF if unicode_mode else 0),
            ctypes.byref(error), ctypes.byref(error_offset), None,
        )
        if not code:
            raise RuntimeError(
                "PCRE2 rejected %r at %d (error %d)" %
                (pattern, error_offset.value, error.value)
            )
        data = self.lib.pcre2_match_data_create_from_pattern_8(code, None)
        if not data:
            self.lib.pcre2_code_free_8(code)
            raise MemoryError("pcre2_match_data_create_from_pattern")
        try:
            result = self.lib.pcre2_match_8(
                code, text_bytes, len(text_bytes), 0, 0, data, None,
            )
            if result == PCRE2_ERROR_NOMATCH:
                return None
            if result < 0:
                raise RuntimeError("PCRE2 match error %d for %r" % (result, pattern))
            count = self.lib.pcre2_get_ovector_count_8(data)
            vector = self.lib.pcre2_get_ovector_pointer_8(data)
            unset = ctypes.c_size_t(-1).value
            spans = tuple(
                None if vector[2 * index] == unset else
                (vector[2 * index], vector[2 * index + 1])
                for index in range(count)
            )
            if not unicode_mode:
                return spans
            offsets = {0: 0}
            byte_offset = 0
            for index, char in enumerate(text):
                byte_offset += len(char.encode("utf-8"))
                offsets[byte_offset] = index + 1
            return tuple(
                None if span is None else (offsets[span[0]], offsets[span[1]])
                for span in spans
            )
        finally:
            self.lib.pcre2_match_data_free_8(data)
            self.lib.pcre2_code_free_8(code)


def macro_results(cases, boolean=False):
    calls = "".join(
        "(report %d (regexp-match%s %s %s))\n" %
        (index, "?" if boolean else "", scheme_string(pattern), scheme_string(text))
        for index, (pattern, text) in enumerate(cases)
    )
    reporter = r'''(define (report index match)
  (display index)
  (display (if match " 1" " 0"))
  (newline))
''' if boolean else r'''(define (report index match)
  (display index)
  (if (not match)
      (display " -1")
      (let ((count (regexp-match-count match)))
        (display " ") (display count)
        (let loop ((group 0))
          (when (< group count)
            (let ((start (regexp-match-start match group))
                  (end (regexp-match-end match group)))
              (display " ")
              (display (if start start -1))
              (display " ")
              (display (if end end -1)))
            (loop (+ group 1))))))
  (newline))
'''
    program = "#!r6rs\n(import (rnrs (6)) (ufo regexp))\n" + reporter + calls
    with tempfile.TemporaryDirectory(prefix=".pcre2-diff-", dir=ROOT / "tests") as directory:
        script = Path(directory) / "oracle.sps"
        script.write_text(program, encoding="utf-8")
        libdirs = os.environ.get("CHEZSCHEMELIBDIRS", ".akku/lib") + ":."
        result = subprocess.run(
            [os.environ.get("SCHEME", "scheme"), "--libdirs", libdirs,
             "--script", str(script)],
            cwd=ROOT, text=True, capture_output=True,
        )
    if result.returncode:
        sys.stderr.write(result.stdout)
        sys.stderr.write(result.stderr)
        raise RuntimeError("Scheme oracle exited with %d" % result.returncode)
    results = {}
    for line in result.stdout.splitlines():
        fields = [int(field) for field in line.split()]
        index = fields[0]
        if boolean:
            if len(fields) != 2 or fields[1] not in (0, 1):
                raise RuntimeError("Bad Scheme boolean output: " + line)
            results[index] = bool(fields[1])
            continue
        if fields[1] == -1:
            results[index] = None
            continue
        count = fields[1]
        spans = fields[2:]
        if len(spans) != count * 2:
            raise RuntimeError("Bad Scheme oracle output: " + line)
        results[index] = tuple(
            None if spans[2 * group] < 0 else
            (spans[2 * group], spans[2 * group + 1])
            for group in range(count)
        )
    if len(results) != len(cases):
        raise RuntimeError("Scheme oracle returned %d of %d results" %
                           (len(results), len(cases)))
    return results


def shrink(value, still_fails):
    granularity = 2
    while value:
        chunk = (len(value) + granularity - 1) // granularity
        reduced = False
        for start in range(0, len(value), chunk):
            candidate = value[:start] + value[start + chunk:]
            if candidate != value and still_fails(candidate):
                value = candidate
                granularity = max(2, granularity - 1)
                reduced = True
                break
        if not reduced:
            if granularity >= len(value):
                break
            granularity = min(len(value), granularity * 2)
    return value


def minimize_failure(pattern, text, pcre2):
    budget = [160]

    def differs(candidate_pattern, candidate_text):
        if budget[0] <= 0:
            return False
        budget[0] -= 1
        try:
            expected = pcre2.match(candidate_pattern, candidate_text)
            actual = macro_results([(candidate_pattern, candidate_text)])[0]
        except (RuntimeError, UnicodeError):
            return False
        return expected != actual

    for _ in range(2):
        previous = (pattern, text)
        text = shrink(text, lambda candidate: differs(pattern, candidate))
        pattern = shrink(pattern, lambda candidate: differs(candidate, text))
        if (pattern, text) == previous:
            break
    return pattern, text


def main():
    cases = generate_cases() + DIRECTED_CASES
    pcre2 = Pcre2()
    scheme = macro_results(cases)
    scheme_boolean = macro_results(cases, boolean=True)
    failures = []
    boolean_failures = []
    for index, (pattern, text) in enumerate(cases):
        expected = pcre2.match(pattern, text)
        actual = scheme[index]
        if expected != actual:
            failures.append((pattern, text, expected, actual))
        boolean_actual = scheme_boolean[index]
        if (expected is not None) != boolean_actual:
            boolean_failures.append((pattern, text, expected is not None, boolean_actual))
    for pattern, text, expected, actual in failures[:20]:
        print("FAIL %r on %r\n  PCRE2: %r\n  Scheme: %r" %
              (pattern, text, expected, actual))
    for pattern, text, expected, actual in boolean_failures[:20]:
        print("BOOLEAN FAIL %r on %r\n  PCRE2: %r\n  Scheme: %r" %
              (pattern, text, expected, actual))
    if failures:
        pattern, text = minimize_failure(failures[0][0], failures[0][1], pcre2)
        print("Minimal failure: %r on %r\n  PCRE2: %r\n  Scheme: %r" %
              (pattern, text, pcre2.match(pattern, text), macro_results([(pattern, text)])[0]))
    if failures or boolean_failures:
        print("PCRE2 differential: %d/%d full and %d/%d boolean cases failed" %
              (len(failures), len(cases), len(boolean_failures), len(cases)))
        return 1
    print("PCRE2 differential: %d full + %d boolean cases passed" %
          (len(cases), len(cases)))
    return 0


if __name__ == "__main__":
    sys.exit(main())
