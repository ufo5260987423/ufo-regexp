/* C POSIX regex (glibc regcomp/regexec) benchmark driver.
 * Prints: name <tab> seconds
 * Only the common subset is benchmarked (no lookahead/backrefs:
 * glibc ERE has no lookahead; backrefs are unreliable across inputs). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <regex.h>

static double now(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return ts.tv_sec + ts.tv_nsec / 1e9;
}

typedef void (*thunk_t)(void);

static void bench(const char *name, thunk_t t, int rounds) {
    t(); /* warmup */
    double best = 1e30;
    for (int i = 0; i < rounds; i++) {
        double t0 = now();
        t();
        double d = now() - t0;
        if (d < best) best = d;
    }
    printf("%s\t%.6f\n", name, best);
}

static regex_t re_lit_anchor, re_lit_search, re_digits, re_words,
    re_group, re_nested, re_backref, re_backref_a;
static const char *ref_text = "word word ";
static const char *texts[9];
static const char *group_miss_text;
static size_t group_span_sink;

static int find_all(const regex_t *re, const char *text) {
    const char *p = text;
    regmatch_t m;
    int count = 0;
    while (*p && regexec(re, p, 1, &m, 0) == 0) {
        count++;
        if (m.rm_eo == 0) { p++; } else { p += m.rm_eo; }
    }
    return count;
}

static int find_all_group(const regex_t *re, const char *text) {
    const char *p = text;
    regmatch_t m[3];
    int count = 0;
    while (*p && regexec(re, p, 3, m, 0) == 0) {
        group_span_sink += m[1].rm_eo - m[1].rm_so;
        count++;
        if (m[0].rm_eo == 0) { p++; } else { p += m[0].rm_eo; }
    }
    return count;
}

static void expect_count(const char *name, int actual, int expected) {
    if (actual != expected) {
        fprintf(stderr, "%s: got %d matches, expected %d\n", name, actual, expected);
        exit(1);
    }
}

static void t_backref(void) { expect_count("backref", find_all(&re_backref, texts[8]), 2000); }
static void t_backref_a(void) { regexec(&re_backref_a, ref_text, 0, NULL, 0); }

static void t_lit_anchor(void) { find_all(&re_lit_anchor, texts[0]); }
static void t_lit_search(void) { expect_count("lit-search", find_all(&re_lit_search, texts[1]), 1); }
static void t_digits(void) { expect_count("cls-digits", find_all(&re_digits, texts[2]), 8000); }
static void t_words(void) { expect_count("cls-words", find_all(&re_words, texts[3]), 20000); }
static void t_group(void) { expect_count("group-extract", find_all_group(&re_group, texts[4]), 3000); }
static void t_group_miss(void) { expect_count("group-miss", find_all(&re_group, group_miss_text), 0); }
static void t_nested500(void) { regexec(&re_nested, texts[5], 0, NULL, 0); }
static void t_nested1000(void) { regexec(&re_nested, texts[6], 0, NULL, 0); }
static void t_cat(void) { regexec(&re_nested, texts[7], 0, NULL, 0); }

int main(void) {
    const char *words[] = {"the","quick","brown","fox","jumps","over","lazy",
                           "dog","alpha","beta","gamma","delta","epsilon","zeta"};
    size_t cap = 1 << 20;
    char *buf = malloc(cap);
    size_t len = 0;
    for (int i = 0; i < 20000; i++) {
        len += snprintf(buf + len, cap - len, "%s%s",
                        words[i % 14], (i % 97 == 0) ? "\n" : " ");
    }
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
    group_miss_text = missbuf;
    texts[3] = buf; /* reuse words text */

    char *a500 = malloc(501); memset(a500, 'a', 500); a500[500] = 0;
    char *a1000 = malloc(1001); memset(a1000, 'a', 1000); a1000[1000] = 0;
    texts[5] = a500;
    texts[6] = a1000;
    char *cat = malloc(24); memset(cat, 'x', 22); cat[22] = 'z'; cat[23] = 0;
    texts[7] = cat;

    regcomp(&re_lit_anchor, "^abcdefghijklmnopqrstuvwxyz0123456789$", REG_EXTENDED | REG_NEWLINE);
    regcomp(&re_lit_search, "needle", REG_EXTENDED);
    regcomp(&re_digits, "[0-9]+", REG_EXTENDED);
    regcomp(&re_words, "[a-z]+", REG_EXTENDED);
    regcomp(&re_group, "([a-z]+)@([a-z]+\\.com)", REG_EXTENDED);
    regcomp(&re_nested, "^(a+)+$", REG_EXTENDED);

    bench("lit-anchor", t_lit_anchor, 7);
    bench("lit-search", t_lit_search, 7);
    bench("cls-digits", t_digits, 7);
    bench("cls-words", t_words, 7);
    bench("group-extract", t_group, 7);
    bench("group-miss", t_group_miss, 7);
    bench("quant-nested-match", t_nested500, 7);
    bench("quant-nested-big", t_nested1000, 7);
    /* no lookahead in POSIX ERE (compile fails); backrefs are a glibc
       GNU extension and do work */
    printf("look-ahead\tN/A (POSIX has no lookahead)\n");
    {
        static char rbuf[1 << 20];
        size_t rl = 0;
        for (int i = 0; i < 2000; i++)
            rl += snprintf(rbuf + rl, sizeof(rbuf) - rl, "word word ");
        texts[8] = rbuf;
    }
    regcomp(&re_backref, "([a-z]+) \\1", REG_EXTENDED);
    regcomp(&re_backref_a, "^([a-z]+) \\1$", REG_EXTENDED);
    bench("backref", t_backref, 7);
    bench("backref-anchored", t_backref_a, 7);
    /* catastrophic case with a nested-quantifier pattern */
    {
        regex_t rec;
        regcomp(&rec, "(x+x+)+y", REG_EXTENDED);
        double best = 1e30;
        for (int i = 0; i < 1; i++) {
            double t0 = now();
            regexec(&rec, texts[7], 0, NULL, 0);
            double d = now() - t0;
            if (d < best) best = d;
        }
        printf("cat-backtrack\t%.6f\n", best);
        regfree(&rec);
    }
    if (group_span_sink == 0) {
        fprintf(stderr, "group spans were not read\n");
        return 1;
    }
    return 0;
}
