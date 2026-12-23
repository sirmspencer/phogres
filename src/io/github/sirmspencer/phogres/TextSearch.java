package io.github.sirmspencer.phogres;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/** full text search with postgres's simple configuration: tsvector and tsquery values, the default parser's common token kinds, and @@ matching */
final class TextSearch {
    private TextSearch() {}

    // values

    static String quoteLexeme(String s) {
        return "'" + s.replace("'", "''") + "'";
    }

    /** lexeme -> sorted positions, empty when it has none */
    static final class TsVector {
        final TreeMap<String, TreeSet<Integer>> entries;

        TsVector(TreeMap<String, TreeSet<Integer>> entries) { this.entries = entries; }

        @Override public String toString() {
            StringBuilder sb = new StringBuilder();
            for (Map.Entry<String, TreeSet<Integer>> en : entries.entrySet()) {
                if (sb.length() > 0) sb.append(' ');
                sb.append(quoteLexeme(en.getKey()));
                if (!en.getValue().isEmpty()) {
                    sb.append(':');
                    boolean first = true;
                    for (int p : en.getValue()) {
                        if (!first) sb.append(',');
                        first = false;
                        sb.append(p);
                    }
                }
            }
            return sb.toString();
        }

        @Override public boolean equals(Object o) { return o instanceof TsVector v && v.entries.equals(entries); }
        @Override public int hashCode() { return entries.hashCode(); }
    }

    /** a query tree node: lex, and, or, not or phrase */
    static final class Q {
        final String op;
        final String lexeme;
        final boolean prefix;
        final String weights;
        final int n;
        final Q l, r;

        private Q(String op, String lexeme, boolean prefix, String weights, int n, Q l, Q r) {
            this.op = op; this.lexeme = lexeme; this.prefix = prefix; this.weights = weights; this.n = n; this.l = l; this.r = r;
        }

        static Q lex(String lexeme, boolean prefix, String weights) { return new Q("lex", lexeme, prefix, weights, 0, null, null); }
        static Q not(Q x) { return new Q("not", null, false, null, 0, x, null); }
        static Q bin(String op, Q l, Q r) { return new Q(op, null, false, null, 0, l, r); }
        static Q phrase(int n, Q l, Q r) { return new Q("phrase", null, false, null, n, l, r); }

        static int priority(String op) {
            return switch (op) { case "or" -> 1; case "and" -> 2; case "phrase" -> 3; case "not" -> 4; default -> 5; };
        }

        String text(int parent) {
            String s;
            switch (op) {
                case "lex":
                    return quoteLexeme(lexeme) + (prefix || !weights.isEmpty() ? ":" + (prefix ? "*" : "") + weights : "");
                case "not":
                    return "!" + l.text(4);
                case "and": s = l.text(2) + " & " + r.text(2); break;
                case "or": s = l.text(1) + " | " + r.text(1); break;
                default: s = l.text(3) + (n == 1 ? " <-> " : " <" + n + "> ") + r.text(3);
            }
            return priority(op) < parent ? "( " + s + " )" : s;
        }

        @Override public String toString() { return text(0); }
        @Override public boolean equals(Object o) { return o instanceof Q q && q.toString().equals(toString()); }
        @Override public int hashCode() { return toString().hashCode(); }
    }

    /** a tsquery; tree is null when it is empty */
    static final class TsQuery {
        final Q tree;

        TsQuery(Q tree) { this.tree = tree; }

        @Override public String toString() { return tree == null ? "" : tree.text(0); }
        @Override public boolean equals(Object o) { return o instanceof TsQuery q && q.toString().equals(toString()); }
        @Override public int hashCode() { return toString().hashCode(); }
    }

    // tokenizing

    private static boolean alnum(char c) { return c != 0 && Character.isLetterOrDigit(c); }
    private static boolean digit(char c) { return c != 0 && Character.isDigit(c); }

    private static boolean hasLetter(String s) {
        for (int i = 0; i < s.length(); i++) if (Character.isLetter(s.charAt(i))) return true;
        return false;
    }

    private static char at(String s, int i) { return i >= 0 && i < s.length() ? s.charAt(i) : 0; }

    private static int runEnd(String s, int i) {
        int j = i;
        while (alnum(at(s, j))) j++;
        return j;
    }

    private static int digitsEnd(String s, int i) {
        int j = i;
        while (digit(at(s, j))) j++;
        return j;
    }

    /** the words postgres's default parser finds in s, in order: words of letters and digits, hyphenated words
     * (the whole word, then each part), signed numbers, and dotted forms such as hosts, emails, versions and decimals kept whole */
    static List<String> tokens(String s) {
        List<String> out = new ArrayList<>();
        int n = s.length();
        int i = 0;
        while (i < n) {
            char c = s.charAt(i);
            if (c == '/' && alnum(at(s, i + 1)) && !alnum(at(s, i - 1))) {
                // file paths
                int j = i;
                while (at(s, j) == '/' && alnum(at(s, j + 1))) {
                    int k = runEnd(s, j + 1);
                    while ((at(s, k) == '.' || at(s, k) == '_' || at(s, k) == '-') && alnum(at(s, k + 1))) k = runEnd(s, k + 1);
                    j = k;
                }
                out.add(s.substring(i, j));
                i = j;
            } else if (c == '-' && digit(at(s, i + 1))) {
                // signed integers and decimals
                int j = digitsEnd(s, i + 1);
                if (at(s, j) == '.' && digit(at(s, j + 1))) j = digitsEnd(s, j + 1);
                out.add(s.substring(i, j));
                i = j;
            } else if (alnum(c)) {
                int j = runEnd(s, i);
                int dotted = j;
                while ((at(s, dotted) == '.' || at(s, dotted) == '@') && alnum(at(s, dotted + 1))) dotted = runEnd(s, dotted + 1);
                if (dotted > j) {
                    out.add(s.substring(i, dotted));
                    i = dotted;
                    continue;
                }
                // a hyphenated word whose parts all have letters indexes the whole and each part
                List<String> parts = new ArrayList<>(List.of(s.substring(i, j)));
                int k = j;
                while (at(s, k) == '-' && alnum(at(s, k + 1))) {
                    int e = runEnd(s, k + 1);
                    String part = s.substring(k + 1, e);
                    if (!hasLetter(part)) break;
                    parts.add(part);
                    k = e;
                }
                if (parts.size() > 1 && hasLetter(parts.get(0))) {
                    out.add(s.substring(i, k));
                    out.addAll(parts);
                    i = k;
                } else {
                    out.add(s.substring(i, j));
                    i = j;
                }
            } else {
                i++;
            }
        }
        return out;
    }

    /** postgres's english stop words (tsearch_data/english.stop) */
    private static final Set<String> STOP_WORDS = Set.of(("i me my myself we our ours ourselves you your yours yourself yourselves "
        + "he him his himself she her hers herself it its itself they them their theirs themselves what which who whom this that "
        + "these those am is are was were be been being have has had having do does did doing a an the and but if or because as "
        + "until while of at by for with about against between into through during before after above below to from up down in "
        + "out on off over under again further then once here there when where why how all any both each few more most other "
        + "some such no nor not only own same so than too very s t can will just don should now").split(" "));

    private static final Pattern WORD = Pattern.compile("[\\p{L}-]*\\p{L}[\\p{L}-]*");

    /** whether config is english rather than simple, the two configurations pg-tester has */
    static boolean english(Object config) {
        String c = String.valueOf(config).toLowerCase();
        if (c.startsWith("pg_catalog.")) c = c.substring("pg_catalog.".length());
        if (c.equals("english")) return true;
        if (c.equals("simple")) return false;
        throw SqlErr.unsupported("text search configuration \"%s\" (only simple and english are supported)", config);
    }

    /** text's lexemes, each token in lower case. english stems words, those of letters and hyphens,
     *  and gives null for a stop word, which is dropped but still takes a position */
    static List<String> lexemes(boolean english, String s) {
        List<String> out = new ArrayList<>();
        for (String t : tokens(s)) {
            String lower = t.toLowerCase();
            if (!english || !WORD.matcher(lower).matches()) out.add(lower);
            else out.add(STOP_WORDS.contains(lower) ? null : EnglishStemmer.stem(lower));
        }
        return out;
    }

    // tsvector

    static TsVector toTsvector(Object config, String text) {
        TreeMap<String, TreeSet<Integer>> m = new TreeMap<>();
        int p = 1;
        for (String lexeme : lexemes(english(config), text)) {
            if (lexeme != null) m.computeIfAbsent(lexeme, k -> new TreeSet<>()).add(p);
            p++;
        }
        return new TsVector(m);
    }

    private static final Pattern VECTOR_ITEM = Pattern.compile("'((?:[^']|'')*)'(?::([\\d,A-Da-d]+))?|([^\\s':]+)(?::([\\d,A-Da-d]+))?");
    private static final Pattern DIGITS = Pattern.compile("\\d+");

    /** tsvector input: lexemes, quoted or bare, each with optional positions; weights are ignored */
    static TsVector parseTsvector(String s) {
        TreeMap<String, TreeSet<Integer>> m = new TreeMap<>();
        Matcher mt = VECTOR_ITEM.matcher(s);
        while (mt.find()) {
            String quoted = mt.group(1);
            String lexeme = quoted != null ? quoted.replace("''", "'") : mt.group(3);
            String pos = quoted != null ? mt.group(2) : mt.group(4);
            TreeSet<Integer> ps = m.computeIfAbsent(lexeme, k -> new TreeSet<>());
            if (pos != null) {
                for (String part : pos.split(",")) {
                    Matcher d = DIGITS.matcher(part);
                    if (d.find()) ps.add(Integer.parseInt(d.group()));
                }
            }
        }
        return new TsVector(m);
    }

    /** a || b: b's positions follow a's last */
    static TsVector concat(TsVector a, TsVector b) {
        int shift = 0;
        for (TreeSet<Integer> ps : a.entries.values()) if (!ps.isEmpty()) shift = Math.max(shift, ps.last());
        TreeMap<String, TreeSet<Integer>> m = new TreeMap<>();
        for (Map.Entry<String, TreeSet<Integer>> en : a.entries.entrySet()) m.put(en.getKey(), new TreeSet<>(en.getValue()));
        for (Map.Entry<String, TreeSet<Integer>> en : b.entries.entrySet()) {
            TreeSet<Integer> ps = m.computeIfAbsent(en.getKey(), k -> new TreeSet<>());
            for (int p : en.getValue()) ps.add(p + shift);
        }
        return new TsVector(m);
    }

    // tsquery

    private static SqlErr syntaxError(String s) {
        return SqlErr.of("42601", "syntax error in tsquery: \"%s\"", s);
    }

    /** an operator over two parts, either of which may have had no lexemes */
    private static Q combine(String op, int n, Q l, Q r) {
        if (l == null) return r;
        if (r == null) return l;
        return op.equals("phrase") ? Q.phrase(n, l, r) : Q.bin(op, l, r);
    }

    /** lexemes in a row. a dropped stop word (null) between two widens their distance */
    private static Q phraseOf(List<String> lexs, boolean prefix, String weights) {
        Q acc = null;
        int distance = 1;
        for (String lexeme : lexs) {
            if (lexeme == null) { if (acc != null) distance++; continue; }
            acc = combine("phrase", distance, acc, Q.lex(lexeme, prefix, weights));
            distance = 1;
        }
        return acc;
    }

    private static final Pattern PHRASE_OP = Pattern.compile("^<(-|\\d+)>");

    /** to_tsquery syntax. normalize runs each operand through the configuration, as to_tsquery does; the ::tsquery cast keeps operands as written */
    static TsQuery parseTsquery(String s, boolean normalize) { return parseTsquery(s, normalize, false); }

    static TsQuery parseTsquery(String s, boolean normalize, boolean english) {
        QueryParser p = new QueryParser(s, normalize, english);
        p.skip();
        if (p.at() == 0) return new TsQuery(null);
        Q tree = p.orExpr();
        p.skip();
        if (p.at() != 0) throw syntaxError(s);
        return new TsQuery(tree);
    }

    private static final class QueryParser {
        final String s;
        final boolean normalize, english;
        int pos;

        QueryParser(String s, boolean normalize, boolean english) { this.s = s; this.normalize = normalize; this.english = english; }

        char at() { return pos < s.length() ? s.charAt(pos) : 0; }

        void skip() { while (at() != 0 && Character.isWhitespace(at())) pos++; }

        void expect(char c) {
            skip();
            if (at() == c) pos++; else throw syntaxError(s);
        }

        Q operand() {
            String text;
            if (at() == '\'') {
                StringBuilder sb = new StringBuilder();
                pos++;
                while (true) {
                    char c = at();
                    if (c == 0) throw syntaxError(s);
                    if (c == '\'' && pos + 1 < s.length() && s.charAt(pos + 1) == '\'') { sb.append('\''); pos += 2; }
                    else if (c == '\'') { pos++; break; }
                    else { sb.append(c); pos++; }
                }
                text = sb.toString();
            } else {
                int start = pos;
                while (at() != 0 && !Character.isWhitespace(at()) && "&|!()<:".indexOf(at()) < 0) pos++;
                text = s.substring(start, pos);
            }
            if (text.isEmpty()) throw syntaxError(s);
            boolean prefix = false;
            String weights = "";
            if (at() == ':') {
                pos++;
                int start = pos;
                while (at() != 0 && "*abcdABCD".indexOf(at()) >= 0) pos++;
                String suffix = s.substring(start, pos);
                prefix = suffix.contains("*");
                TreeSet<Character> ws = new TreeSet<>();
                for (char w : suffix.replace("*", "").toUpperCase().toCharArray()) ws.add(w);
                StringBuilder sb = new StringBuilder();
                for (char w : ws) sb.append(w);
                weights = sb.toString();
            }
            return normalize ? phraseOf(lexemes(english, text), prefix, weights) : Q.lex(text, prefix, weights);
        }

        Q unary() {
            skip();
            char c = at();
            if (c == '!') {
                pos++;
                Q x = unary();
                return x == null ? null : Q.not(x);
            }
            if (c == '(') {
                pos++;
                Q x = orExpr();
                expect(')');
                return x;
            }
            if (c == 0 || "&|)<:".indexOf(c) >= 0) throw syntaxError(s);
            return operand();
        }

        /** an operand that was only stop words drops out, and its distance carries to the next */
        Q phraseExpr() {
            Q l = unary();
            int carry = 0;
            while (true) {
                skip();
                if (at() != '<') return l;
                Matcher m = PHRASE_OP.matcher(s.substring(pos));
                if (!m.find()) return l;
                pos += m.group().length();
                int n = m.group(1).equals("-") ? 1 : Integer.parseInt(m.group(1));
                Q r = unary();
                if (r == null) { if (l != null) carry += n; continue; }
                l = combine("phrase", n + carry, l, r);
                carry = 0;
            }
        }

        Q andExpr() {
            Q l = phraseExpr();
            while (true) {
                skip();
                if (at() != '&') return l;
                pos++;
                l = combine("and", 0, l, phraseExpr());
            }
        }

        Q orExpr() {
            Q l = andExpr();
            while (true) {
                skip();
                if (at() != '|') return l;
                pos++;
                l = combine("or", 0, l, andExpr());
            }
        }
    }

    static TsQuery toTsquery(Object config, String text) {
        return parseTsquery(text, true, english(config));
    }

    static TsQuery plaintoTsquery(Object config, String text) {
        Q acc = null;
        for (String lexeme : lexemes(english(config), text))
            if (lexeme != null) acc = combine("and", 0, acc, Q.lex(lexeme, false, ""));
        return new TsQuery(acc);
    }

    static TsQuery phrasetoTsquery(Object config, String text) {
        return new TsQuery(phraseOf(lexemes(english(config), text), false, ""));
    }

    private static final Pattern WEB_TERM = Pattern.compile("(-?)\"([^\"]*)\"?|(\\S+)");

    /** quoted text is a phrase, -word negates, other words are ANDed, and OR between them is |,
     *  binding more loosely than the ANDs */
    static TsQuery websearchToTsquery(Object config, String text) {
        boolean english = english(config);
        Q done = null, acc = null;
        boolean or = false;
        Matcher m = WEB_TERM.matcher(text);
        while (m.find()) {
            String word = m.group(3);
            if (word != null && word.toLowerCase().equals("or") && acc != null) {
                or = true;
                continue;
            }
            boolean negated;
            String t;
            if (word != null) {
                negated = word.startsWith("-") && word.length() > 1;
                t = negated ? word.substring(1) : word;
            } else {
                negated = "-".equals(m.group(1));
                t = m.group(2);
            }
            Q term = phraseOf(lexemes(english, t), false, "");
            if (term != null && negated) term = Q.not(term);
            if (term != null) {
                if (or) { done = combine("or", 0, done, acc); acc = term; }
                else acc = combine("and", 0, acc, term);
                or = false;
            }
        }
        return new TsQuery(combine("or", 0, done, acc));
    }

    // matching

    /** positions where node matches, for phrase operators */
    private static TreeSet<Integer> positions(TreeMap<String, TreeSet<Integer>> entries, Q node) {
        switch (node.op) {
            case "lex": {
                if (!node.prefix) {
                    TreeSet<Integer> ps = entries.get(node.lexeme);
                    return ps == null ? new TreeSet<>() : ps;
                }
                TreeSet<Integer> out = new TreeSet<>();
                for (Map.Entry<String, TreeSet<Integer>> en : entries.tailMap(node.lexeme, true).entrySet()) {
                    if (!en.getKey().startsWith(node.lexeme)) break;
                    out.addAll(en.getValue());
                }
                return out;
            }
            case "phrase": {
                TreeSet<Integer> ls = positions(entries, node.l);
                TreeSet<Integer> out = new TreeSet<>();
                for (int p : positions(entries, node.r)) if (ls.contains(p - node.n)) out.add(p);
                return out;
            }
            case "and": case "or": {
                TreeSet<Integer> a = positions(entries, node.l), b = positions(entries, node.r);
                if (node.op.equals("and") && (a.isEmpty() || b.isEmpty())) return new TreeSet<>();
                TreeSet<Integer> out = new TreeSet<>(a);
                out.addAll(b);
                return out;
            }
            default:
                throw SqlErr.unsupported("! inside a phrase in tsquery");
        }
    }

    private static boolean matches(TreeMap<String, TreeSet<Integer>> entries, Q node) {
        switch (node.op) {
            case "lex": {
                // lexemes from to_tsvector carry the default weight D
                if (!(node.weights.isEmpty() || node.weights.contains("D"))) return false;
                if (!node.prefix) return entries.containsKey(node.lexeme);
                String k = entries.ceilingKey(node.lexeme);
                return k != null && k.startsWith(node.lexeme);
            }
            case "and": return matches(entries, node.l) && matches(entries, node.r);
            case "or": return matches(entries, node.l) || matches(entries, node.r);
            case "not": return !matches(entries, node.l);
            default: return !positions(entries, node).isEmpty();
        }
    }

    /** tsvector @@ tsquery. an empty query matches nothing */
    static boolean match(TsVector v, TsQuery q) {
        return q.tree != null && matches(v.entries, q.tree);
    }
}
