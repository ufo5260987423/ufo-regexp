import java.util.regex.*;
import java.util.Locale;

public class Bench {
    static String wordsText;
    static String digitsText;
    static String haystack;
    static String nestedWords;
    static String reversedWords;
    static String refText;
    static long groupSpanSink;

    interface Thunk { void run(); }

    static String repeat(String s, int n) {
        StringBuilder b = new StringBuilder(s.length() * n);
        for (int i = 0; i < n; i++) b.append(s);
        return b.toString();
    }

    static void requireCount(int actual, int expected) {
        if (actual != expected) throw new AssertionError(actual + " != " + expected);
    }

    static void bench(String name, Thunk t, int rounds) {
        for (int i = 0; i < 200; i++) t.run();  // JIT warmup and fixture validation
        double best = Double.POSITIVE_INFINITY;
        for (int i = 0; i < rounds; i++) {
            long t0 = System.nanoTime();
            t.run();
            best = Math.min(best, (System.nanoTime() - t0) / 1e9);
        }
        System.out.printf(Locale.US, "%s\t%.6f%n", name, best);
    }

    public static void main(String[] args) {
        String[] words = ("the quick brown fox jumps over lazy dog alpha beta gamma "
                          + "delta epsilon zeta ").split(" ");
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < 20000; i++) {
            sb.append(words[i % words.length]).append(' ');
            if (i % 97 == 0) sb.append('\n');
        }
        wordsText = sb.toString();

        sb = new StringBuilder();
        for (int i = 0; i < 8000; i++) sb.append(i * 37).append(';');
        digitsText = sb.toString();

        haystack = repeat("x", 50000) + "needle" + repeat("x", 50000);
        nestedWords = repeat("user@example.com ", 3000);
        reversedWords = new StringBuilder(nestedWords).reverse().toString();
        refText = repeat("word word ", 2000);

        bench("lit-anchor", () -> {
            Matcher m = Pattern.compile("^abcdefghijklmnopqrstuvwxyz0123456789$",
                                        Pattern.MULTILINE).matcher(wordsText);
            m.find();
        }, 7);

        bench("lit-search", () -> {
            Pattern.compile("needle").matcher(haystack).find();
        }, 7);

        bench("cls-digits", () -> {
            Matcher m = Pattern.compile("\\d+").matcher(digitsText);
            int n = 0;
            while (m.find()) n++;
            requireCount(n, 8000);
        }, 7);

        bench("cls-words", () -> {
            Matcher m = Pattern.compile("[a-z]+").matcher(wordsText);
            int n = 0;
            while (m.find()) n++;
            requireCount(n, 20000);
        }, 7);

        bench("group-extract", () -> {
            Matcher m = Pattern.compile("([a-z]+)@([a-z]+\\.com)").matcher(nestedWords);
            int n = 0;
            while (m.find()) {
                groupSpanSink += m.end(1) - m.start(1);
                n++;
            }
            requireCount(n, 3000);
        }, 7);

        bench("group-miss", () -> {
            Matcher m = Pattern.compile("([a-z]+)@([a-z]+\\.com)").matcher(reversedWords);
            int n = 0;
            while (m.find()) n++;
            requireCount(n, 0);
        }, 7);

        bench("quant-nested-match", () -> {
            Pattern.compile("^(a+)+$").matcher(repeat("a", 500)).matches();
        }, 7);

        bench("quant-nested-big", () -> {
            Pattern.compile("^(a+)+$").matcher(repeat("a", 1000)).matches();
        }, 7);

        bench("look-ahead", () -> {
            Matcher m = Pattern.compile("user(?=@)").matcher(nestedWords);
            int n = 0;
            while (m.find()) n++;
            requireCount(n, 3000);
        }, 7);

        bench("backref", () -> {
            Matcher m = Pattern.compile("(\\w+) \\1").matcher(refText);
            int n = 0;
            while (m.find()) n++;
            requireCount(n, 2000);
        }, 7);

        bench("backref-anchored", () -> {
            Pattern.compile("^(\\w+) \\1$").matcher("repeat repeat").matches();
        }, 7);

        bench("cat-backtrack", () -> {
            Pattern.compile("(x+x+)+y").matcher(repeat("x", 22) + "z").matches();
        }, 3);

        if (groupSpanSink <= 0) throw new AssertionError("group spans were not read");
    }
}
