/* PCRE2 benchmark driver (pcre2_match, or pcre2_jit_match with -DPCRE2_JIT).
 * Same cases as bench.c / bench.py / Bench.java / bench.sps.
 * Prints: name <tab> seconds
 *
 * Build (nix store paths as of 2026-11-04):
 *   gcc -O3 -I/nix/store/hk9hld034ajvcyvbk9r31qya4f4rn3k3-pcre2-10.48-dev/include \
 *       -o bench-pcre2 bench-pcre2.c \
 *       -L/nix/store/6vqahj875znq0wlsy1bg926yki3d5m4r-pcre2-10.48/lib -lpcre2-8 \
 *       -Wl,-rpath,/nix/store/6vqahj875znq0wlsy1bg926yki3d5m4r-pcre2-10.48/lib
 * JIT build: use the same flags plus -DPCRE2_JIT and output bench-pcre2-jit.
 */
#define PCRE2_CODE_UNIT_WIDTH 8
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <pcre2.h>

#ifdef PCRE2_JIT
#define BENCH_PREFIX "jit-"
#else
#define BENCH_PREFIX ""
#endif

static double now(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return ts.tv_sec + ts.tv_nsec / 1e9;
}

typedef void (*thunk_t)(void);

static void bench(const char *name, thunk_t t, int rounds) {
    t();
    double best = 1e30;
    for (int i = 0; i < rounds; i++) {
        double t0 = now();
        t();
        double d = now() - t0;
        if (d < best) best = d;
    }
    printf(BENCH_PREFIX "%s\t%.6f\n", name, best);
}

static pcre2_code *compile(const char *pat) {
    int err; PCRE2_SIZE erroff;
    pcre2_code *re = pcre2_compile((PCRE2_SPTR)pat, PCRE2_ZERO_TERMINATED, PCRE2_MULTILINE,
                                   &err, &erroff, NULL);
    if (!re) {
        fprintf(stderr, "compile failed: %s at %zu\n", pat, (size_t)erroff);
        exit(1);
    }
#ifdef PCRE2_JIT
    int jit_rc = pcre2_jit_compile(re, PCRE2_JIT_COMPLETE);
    if (jit_rc != 0) {
        fprintf(stderr, "JIT compile failed (%d): %s\n", jit_rc, pat);
        exit(1);
    }
#endif
    return re;
}

static pcre2_match_data *md;

static int run_match(const pcre2_code *re, PCRE2_SPTR subject, PCRE2_SIZE length,
                     PCRE2_SIZE start, uint32_t options, pcre2_match_data *match_data) {
#ifdef PCRE2_JIT
    return pcre2_jit_match(re, subject, length, start, options, match_data, NULL);
#else
    return pcre2_match(re, subject, length, start, options, match_data, NULL);
#endif
}

/* count matches of re in text */
static int find_all(pcre2_code *re, const char *text, size_t len) {
    int count = 0;
    PCRE2_SIZE start = 0;
    int rc;
    while (start <= len &&
           (rc = run_match(re, (PCRE2_SPTR)text, len, start, 0, md)) >= 0) {
        PCRE2_SIZE *ov = pcre2_get_ovector_pointer(md);
        count++;
        PCRE2_SIZE next = ov[1];
        if (next == start) next++;   /* empty match: advance */
        start = next;
    }
    return count;
}

static size_t group_span_sink;

static int find_all_group(pcre2_code *re, const char *text, size_t len) {
    int count = 0;
    PCRE2_SIZE start = 0;
    int rc;
    while (start <= len &&
           (rc = run_match(re, (PCRE2_SPTR)text, len, start, 0, md)) >= 0) {
        PCRE2_SIZE *ov = pcre2_get_ovector_pointer(md);
        group_span_sink += ov[3] - ov[2];
        count++;
        PCRE2_SIZE next = ov[1];
        if (next == start) next++;
        start = next;
    }
    return count;
}

static void expect_count(const char *name, int actual, int expected) {
    if (actual != expected) {
        fprintf(stderr, "%s: got %d matches, expected %d\n", name, actual, expected);
        exit(1);
    }
}

static const char *texts[9];

static pcre2_code *re_anchor, *re_search, *re_digits, *re_words,
    *re_group, *re_nested, *re_look, *re_backref, *re_backref_a, *re_cat;

static void t_anchor(void) { find_all(re_anchor, texts[0], strlen(texts[0])); }
static void t_search(void) { expect_count("lit-search", find_all(re_search, texts[1], strlen(texts[1])), 1); }
static void t_digits(void) { expect_count("cls-digits", find_all(re_digits, texts[2], strlen(texts[2])), 8000); }
static void t_words(void) { expect_count("cls-words", find_all(re_words, texts[0], strlen(texts[0])), 20000); }
static void t_group(void) { expect_count("group-extract", find_all_group(re_group, texts[4], strlen(texts[4])), 3000); }
static void t_group_miss(void) { expect_count("group-miss", find_all(re_group, texts[3], strlen(texts[3])), 0); }
static void t_nested500(void) {
    pcre2_match_data *m = pcre2_match_data_create_from_pattern(re_nested, NULL);
    run_match(re_nested, (PCRE2_SPTR)texts[5], strlen(texts[5]), 0, 0, m);
    pcre2_match_data_free(m);
}
static void t_nested1000(void) {
    pcre2_match_data *m = pcre2_match_data_create_from_pattern(re_nested, NULL);
    run_match(re_nested, (PCRE2_SPTR)texts[6], strlen(texts[6]), 0, 0, m);
    pcre2_match_data_free(m);
}
static void t_look(void) { expect_count("look-ahead", find_all(re_look, texts[4], strlen(texts[4])), 3000); }
static void t_backref(void) { expect_count("backref", find_all(re_backref, texts[8], strlen(texts[8])), 2000); }
static void t_backref_a(void) {
    run_match(re_backref_a, (PCRE2_SPTR)"repeat repeat", 13, 0, 0, md);
}
static void t_cat(void) {
    pcre2_match_data *m = pcre2_match_data_create_from_pattern(re_cat, NULL);
    run_match(re_cat, (PCRE2_SPTR)texts[7], strlen(texts[7]), 0,
              PCRE2_ANCHORED, m);
    pcre2_match_data_free(m);
}

int main(void) {
#ifdef PCRE2_JIT
    uint32_t jit_available = 0;
    if (pcre2_config(PCRE2_CONFIG_JIT, &jit_available) != 0 || !jit_available) {
        fprintf(stderr, "PCRE2 JIT is not available\n");
        return 1;
    }
#endif
    const char *words[] = {"the","quick","brown","fox","jumps","over","lazy",
                           "dog","alpha","beta","gamma","delta","epsilon","zeta"};
    size_t cap = 1 << 20;
    char *buf = malloc(cap);
    size_t len = 0;
    for (int i = 0; i < 20000; i++)
        len += snprintf(buf + len, cap - len, "%s%s",
                        words[i % 14], (i % 97 == 0) ? "\n" : " ");
    texts[0] = buf;

    texts[1] = malloc(100100);
    memset((char *)texts[1], 'x', 100000);
    memcpy((char *)texts[1] + 50000, "needle", 6);

    char *dbuf = malloc(1 << 20);
    len = 0;
    for (int i = 0; i < 8000; i++)
        len += snprintf(dbuf + len, (1 << 20) - len, "%d;", i * 37);
    texts[2] = dbuf;

    char *ebuf = malloc(1 << 20);
    len = 0;
    for (int i = 0; i < 3000; i++)
        len += snprintf(ebuf + len, (1 << 20) - len, "user@example.com ");
    texts[4] = ebuf;
    size_t email_len = len;
    char *missbuf = malloc(email_len + 1);
    for (size_t i = 0; i < email_len; i++)
        missbuf[i] = ebuf[email_len - i - 1];
    missbuf[email_len] = 0;
    texts[3] = missbuf;

    char *rbuf = malloc(1 << 20);
    len = 0;
    for (int i = 0; i < 2000; i++) {
        memcpy(rbuf + len, "word word ", 10);
        len += 10;
    }
    rbuf[len] = 0;
    texts[8] = rbuf;

    char *a500 = malloc(501); memset(a500, 'a', 500); a500[500] = 0;
    char *a1000 = malloc(1001); memset(a1000, 'a', 1000); a1000[1000] = 0;
    texts[5] = a500;
    texts[6] = a1000;
    char *cat = malloc(24); memset(cat, 'x', 22); cat[22] = 'z'; cat[23] = 0;
    texts[7] = cat;

    md = pcre2_match_data_create(32, NULL);

    re_anchor   = compile("^abcdefghijklmnopqrstuvwxyz0123456789$");
    re_search   = compile("needle");
    re_digits   = compile("\\d+");
    re_words    = compile("[a-z]+");
    re_group    = compile("([a-z]+)@([a-z]+\\.com)");
    re_nested   = compile("^(a+)+$");
    re_look     = compile("user(?=@)");
    re_backref  = compile("(\\w+) \\1");
    re_backref_a = compile("^(\\w+) \\1$");
    re_cat      = compile("(x+x+)+y");

    bench("lit-anchor", t_anchor, 7);
    bench("lit-search", t_search, 7);
    bench("cls-digits", t_digits, 7);
    bench("cls-words", t_words, 7);
    bench("group-extract", t_group, 7);
    bench("group-miss", t_group_miss, 7);
    bench("quant-nested-match", t_nested500, 7);
    bench("quant-nested-big", t_nested1000, 7);
    bench("look-ahead", t_look, 7);
    bench("backref", t_backref, 7);
    bench("backref-anchored", t_backref_a, 7);
    /* catastrophic backtracking: 22 x's + z.  PCRE2 default match_limit
       (10M) aborts the match; measure the abort cost. */
    bench("cat-backtrack", t_cat, 3);

    if (group_span_sink == 0) {
        fprintf(stderr, "group spans were not read\n");
        return 1;
    }
    return 0;
}
