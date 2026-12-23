package io.github.sirmspencer.phogres;

import java.util.Map;
import java.util.Set;

/** the Snowball English (Porter2) stemmer, which the english text search configuration uses.
 *  follows the algorithm at snowballstem.org/algorithms/english/stemmer.html */
final class EnglishStemmer {
    private EnglishStemmer() {}

    private static final Map<String, String> EXCEPTIONS = Map.ofEntries(
        Map.entry("skis", "ski"), Map.entry("skies", "sky"), Map.entry("dying", "die"), Map.entry("lying", "lie"), Map.entry("tying", "tie"),
        Map.entry("idly", "idl"), Map.entry("gently", "gentl"),
        Map.entry("ugly", "ugli"), Map.entry("early", "earli"), Map.entry("only", "onli"), Map.entry("singly", "singl"),
        Map.entry("sky", "sky"), Map.entry("news", "news"), Map.entry("howe", "howe"), Map.entry("atlas", "atlas"),
        Map.entry("cosmos", "cosmos"), Map.entry("bias", "bias"), Map.entry("andes", "andes"));

    private static final Set<String> AFTER_STEP_1A = Set.of("inning", "outing", "canning", "herring", "earring", "proceed", "exceed", "succeed");

    private static boolean vowel(char c) { return c == 'a' || c == 'e' || c == 'i' || c == 'o' || c == 'u' || c == 'y'; }

    private static boolean isDouble(String w) {
        int n = w.length();
        if (n < 2 || w.charAt(n - 1) != w.charAt(n - 2)) return false;
        return "bdfgmnprt".indexOf(w.charAt(n - 1)) >= 0;
    }

    /** start of the region after the first non-vowel that follows a vowel, from index from */
    private static int region(String w, int from) {
        for (int i = from + 1; i < w.length(); i++)
            if (!vowel(w.charAt(i)) && vowel(w.charAt(i - 1))) return i + 1;
        return w.length();
    }

    /** whether w ends in a short syllable */
    private static boolean shortSyllable(String w) {
        int n = w.length();
        if (n == 2) return vowel(w.charAt(0)) && !vowel(w.charAt(1));
        if (n < 3) return false;
        char a = w.charAt(n - 3), b = w.charAt(n - 2), c = w.charAt(n - 1);
        return !vowel(a) && vowel(b) && !vowel(c) && c != 'w' && c != 'x' && c != 'Y';
    }

    private static boolean hasVowel(String s) {
        for (int i = 0; i < s.length(); i++) if (vowel(s.charAt(i))) return true;
        return false;
    }

    /** the longest of suffixes w ends with, or null */
    private static String longest(String w, String... suffixes) {
        String best = null;
        for (String s : suffixes) if (w.endsWith(s) && (best == null || s.length() > best.length())) best = s;
        return best;
    }

    private static String cut(String w, String suffix) { return w.substring(0, w.length() - suffix.length()); }

    static String stem(String word) {
        if (word.length() <= 2) return word;
        String exception = EXCEPTIONS.get(word);
        if (exception != null) return exception;
        String w = word.startsWith("'") ? word.substring(1) : word;

        // an initial y, or a y after a vowel, is a consonant
        StringBuilder sb = new StringBuilder(w);
        for (int i = 0; i < sb.length(); i++)
            if (sb.charAt(i) == 'y' && (i == 0 || vowel(sb.charAt(i - 1)))) sb.setCharAt(i, 'Y');
        w = sb.toString();

        int r1 = w.startsWith("gener") || w.startsWith("arsen") ? 5 : w.startsWith("commun") ? 6 : region(w, 0);
        int r2 = region(w, r1);

        // step 0
        String s = longest(w, "'", "'s", "'s'");
        if (s != null) w = cut(w, s);

        // step 1a
        s = longest(w, "sses", "ied", "ies", "us", "ss", "s");
        if (s != null) {
            switch (s) {
                case "sses" -> w = cut(w, s) + "ss";
                case "ied", "ies" -> w = cut(w, s) + (w.length() > 4 ? "i" : "ie");
                case "s" -> { if (hasVowel(w.substring(0, Math.max(0, w.length() - 2)))) w = cut(w, s); }
                default -> { }
            }
        }
        if (AFTER_STEP_1A.contains(w)) return w;

        // step 1b
        s = longest(w, "eed", "eedly", "ed", "edly", "ing", "ingly");
        if (s != null) {
            if (s.equals("eed") || s.equals("eedly")) {
                if (w.length() - s.length() >= r1) w = cut(w, s) + "ee";
            } else if (hasVowel(cut(w, s))) {
                w = cut(w, s);
                if (w.endsWith("at") || w.endsWith("bl") || w.endsWith("iz")) w += "e";
                else if (isDouble(w)) w = w.substring(0, w.length() - 1);
                else if (shortSyllable(w) && r1 >= w.length()) w += "e";
            }
        }

        // step 1c
        int n = w.length();
        if (n > 2 && (w.charAt(n - 1) == 'y' || w.charAt(n - 1) == 'Y') && !vowel(w.charAt(n - 2)))
            w = w.substring(0, n - 1) + "i";

        // step 2
        s = longest(w, "tional", "enci", "anci", "abli", "entli", "izer", "ization", "ational", "ation", "ator",
            "alism", "aliti", "alli", "fulness", "ousli", "ousness", "iveness", "iviti", "biliti", "bli", "ogi",
            "fulli", "lessli", "li");
        if (s != null && w.length() - s.length() >= r1) {
            String base = cut(w, s);
            switch (s) {
                case "tional" -> w = base + "tion";
                case "enci" -> w = base + "ence";
                case "anci" -> w = base + "ance";
                case "abli" -> w = base + "able";
                case "entli" -> w = base + "ent";
                case "izer", "ization" -> w = base + "ize";
                case "ational", "ation", "ator" -> w = base + "ate";
                case "alism", "aliti", "alli" -> w = base + "al";
                case "fulness" -> w = base + "ful";
                case "ousli", "ousness" -> w = base + "ous";
                case "iveness", "iviti" -> w = base + "ive";
                case "biliti", "bli" -> w = base + "ble";
                case "ogi" -> { if (base.endsWith("l")) w = base + "og"; }
                case "fulli" -> w = base + "ful";
                case "lessli" -> w = base + "less";
                case "li" -> { if (!base.isEmpty() && "cdeghkmnrt".indexOf(base.charAt(base.length() - 1)) >= 0) w = base; }
                default -> { }
            }
        }

        // step 3
        s = longest(w, "tional", "ational", "alize", "icate", "iciti", "ical", "ful", "ness", "ative");
        if (s != null && w.length() - s.length() >= r1) {
            String base = cut(w, s);
            switch (s) {
                case "tional" -> w = base + "tion";
                case "ational" -> w = base + "ate";
                case "alize" -> w = base + "al";
                case "icate", "iciti", "ical" -> w = base + "ic";
                case "ful", "ness" -> w = base;
                case "ative" -> { if (w.length() - s.length() >= r2) w = base; }
                default -> { }
            }
        }

        // step 4
        s = longest(w, "al", "ance", "ence", "er", "ic", "able", "ible", "ant", "ement", "ment", "ent", "ism",
            "ate", "iti", "ous", "ive", "ize", "ion");
        if (s != null && w.length() - s.length() >= r2) {
            String base = cut(w, s);
            if (!s.equals("ion")) w = base;
            else if (base.endsWith("s") || base.endsWith("t")) w = base;
        }

        // step 5
        n = w.length();
        if (n > 0 && w.charAt(n - 1) == 'e') {
            String base = w.substring(0, n - 1);
            if (n - 1 >= r2 || (n - 1 >= r1 && !shortSyllable(base))) w = base;
        } else if (n > 1 && w.charAt(n - 1) == 'l' && n - 1 >= r2 && w.charAt(n - 2) == 'l') {
            w = w.substring(0, n - 1);
        }

        return w.replace('Y', 'y');
    }
}
