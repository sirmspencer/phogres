package io.github.sirmspencer.phogres;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * json and jsonb values. data is maps, lists, strings, BigDecimal numbers, booleans and
 * NULL for json null, which differs from sql null. json keeps its input text, as postgres does
 */
public final class Json {
    public static final Object NULL = new Object() { @Override public String toString() { return "null"; } };

    public final Type kind;
    public final Object data;
    private final String text;

    private Json(Type kind, Object data, String text) {
        this.kind = kind; this.data = data; this.text = text;
    }

    public static Json fromData(Object data) { return new Json(Type.JSONB, data, null); }

    public static Json parse(Type kind, String s) {
        Object data = new Parser(s, kind).parseAll();
        return new Json(kind, data, kind == Type.JSON ? s : null);
    }

    public static Json jsonValue(String s) { return parse(Type.JSON, s); }

    public String text() { return text != null ? text : dataText(data); }

    public Json convert(Type k) {
        if (k == kind) return this;
        if (k == Type.JSONB) return new Json(Type.JSONB, data, null);
        return new Json(Type.JSON, data, text());
    }

    // parsing

    private static final class Parser {
        final String s; final Type kind; int pos;
        Parser(String s, Type kind) { this.s = s; this.kind = kind; }

        SqlErr fail() { return SqlErr.of("22P02", "invalid input syntax for type %s", kind.key); }
        int peek() { return pos < s.length() ? s.charAt(pos) : -1; }
        void ws() { while (pos < s.length() && Character.isWhitespace(s.charAt(pos))) pos++; }
        void expect(char c) { if (peek() != c) throw fail(); pos++; }

        Object parseAll() {
            Object v = value();
            ws();
            if (pos < s.length()) throw fail();
            return v;
        }

        Object value() {
            ws();
            int c = peek();
            if (c == '{') {
                pos++; ws();
                Map<String, Object> m = new HashMap<>();
                if (peek() == '}') { pos++; return m; }
                while (true) {
                    ws();
                    String k = string();
                    ws(); expect(':');
                    m.put(k, value());
                    ws();
                    int d = peek();
                    if (d == ',') { pos++; continue; }
                    if (d == '}') { pos++; return m; }
                    throw fail();
                }
            }
            if (c == '[') {
                pos++; ws();
                List<Object> v = new ArrayList<>();
                if (peek() == ']') { pos++; return v; }
                while (true) {
                    v.add(value());
                    ws();
                    int d = peek();
                    if (d == ',') { pos++; continue; }
                    if (d == ']') { pos++; return v; }
                    throw fail();
                }
            }
            if (c == '"') return string();
            if (c == 't') return literal("true", Boolean.TRUE);
            if (c == 'f') return literal("false", Boolean.FALSE);
            if (c == 'n') return literal("null", NULL);
            if (c >= 0) return number();
            throw fail();
        }

        Object literal(String word, Object v) {
            if (!s.startsWith(word, pos)) throw fail();
            pos += word.length();
            return v;
        }

        String string() {
            expect('"');
            StringBuilder sb = new StringBuilder();
            while (true) {
                if (pos >= s.length()) throw fail();
                char c = s.charAt(pos++);
                if (c == '"') return sb.toString();
                if (c == '\\') {
                    if (pos >= s.length()) throw fail();
                    char e = s.charAt(pos++);
                    switch (e) {
                        case '"' -> sb.append('"');
                        case '\\' -> sb.append('\\');
                        case '/' -> sb.append('/');
                        case 'b' -> sb.append('\b');
                        case 'f' -> sb.append('\f');
                        case 'n' -> sb.append('\n');
                        case 'r' -> sb.append('\r');
                        case 't' -> sb.append('\t');
                        case 'u' -> {
                            if (pos + 4 > s.length()) throw fail();
                            sb.append((char) Integer.parseInt(s.substring(pos, pos + 4), 16));
                            pos += 4;
                        }
                        default -> throw fail();
                    }
                } else if (c < 32) throw fail();
                else sb.append(c);
            }
        }

        static final Pattern NUM = Pattern.compile("-?(0|[1-9]\\d*)(\\.\\d+)?([eE][+-]?\\d+)?");

        Object number() {
            int start = pos;
            while (pos < s.length()) {
                char c = s.charAt(pos);
                if (Character.isDigit(c) || c == '-' || c == '+' || c == '.' || c == 'e' || c == 'E') pos++; else break;
            }
            String t = s.substring(start, pos);
            if (!NUM.matcher(t).matches()) throw fail();
            return new BigDecimal(t);
        }
    }

    // writing

    /** jsonb orders object keys by length, then bytewise */
    static final Comparator<String> KEY_ORDER = (a, b) -> {
        byte[] ab = a.getBytes(StandardCharsets.UTF_8), bb = b.getBytes(StandardCharsets.UTF_8);
        if (ab.length != bb.length) return Integer.compare(ab.length, bb.length);
        return Arrays.compareUnsigned(ab, bb);
    };

    static void writeString(StringBuilder sb, String s) {
        sb.append('"');
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            switch (c) {
                case '"' -> sb.append("\\\"");
                case '\\' -> sb.append("\\\\");
                case '\b' -> sb.append("\\b");
                case '\f' -> sb.append("\\f");
                case '\n' -> sb.append("\\n");
                case '\r' -> sb.append("\\r");
                case '\t' -> sb.append("\\t");
                default -> { if (c < 32) sb.append(String.format("\\u%04x", (int) c)); else sb.append(c); }
            }
        }
        sb.append('"');
    }

    static List<String> sortedKeys(Map<String, Object> m) {
        List<String> ks = new ArrayList<>(m.keySet());
        ks.sort(KEY_ORDER);
        return ks;
    }

    @SuppressWarnings("unchecked")
    static void writeData(StringBuilder sb, Object v) {
        if (v instanceof Map<?, ?> mm) {
            Map<String, Object> m = (Map<String, Object>) mm;
            if (m.isEmpty()) { sb.append("{}"); return; }
            sb.append('{');
            boolean first = true;
            for (String k : sortedKeys(m)) {
                if (!first) sb.append(", ");
                first = false;
                writeString(sb, k);
                sb.append(": ");
                writeData(sb, m.get(k));
            }
            sb.append('}');
        } else if (v instanceof List<?> l) {
            sb.append('[');
            for (int i = 0; i < l.size(); i++) {
                if (i > 0) sb.append(", ");
                writeData(sb, l.get(i));
            }
            sb.append(']');
        } else if (v instanceof String s) writeString(sb, s);
        else if (v == NULL) sb.append("null");
        else if (v instanceof Boolean) sb.append(v);
        else if (v instanceof BigDecimal d) sb.append(d.toPlainString());
        else if (v instanceof Number n) sb.append(new BigDecimal(n.toString()).toPlainString());
        else throw SqlErr.of("22023", "cannot convert %s to json", v.getClass().getName());
    }

    public static String dataText(Object v) {
        StringBuilder sb = new StringBuilder();
        writeData(sb, v);
        return sb.toString();
    }

    // equality and ordering

    @SuppressWarnings("unchecked")
    static Object normalize(Object v) {
        if (v instanceof Map<?, ?> m) {
            Map<String, Object> out = new HashMap<>();
            for (Map.Entry<String, Object> e : ((Map<String, Object>) m).entrySet()) out.put(e.getKey(), normalize(e.getValue()));
            return out;
        }
        if (v instanceof List<?> l) {
            List<Object> out = new ArrayList<>(l.size());
            for (Object x : l) out.add(normalize(x));
            return out;
        }
        if (v instanceof BigDecimal d) {
            BigDecimal s = d.stripTrailingZeros();
            return s.scale() < 0 ? s.setScale(0) : s;
        }
        return v;
    }

    public Object normalizedKey() { return List.of("json", normalize(data)); }

    private static int rank(Object v) {
        if (v == NULL) return 0;
        if (v instanceof String) return 1;
        if (v instanceof BigDecimal) return 2;
        if (v instanceof Boolean) return 3;
        if (v instanceof List) return 4;
        return 5;
    }

    @SuppressWarnings({"unchecked", "rawtypes"})
    private static int compareData(Object a, Object b) {
        int ra = rank(a), rb = rank(b);
        if (ra != rb) return Integer.compare(ra, rb);
        if (a instanceof List<?> x) {
            List<?> y = (List<?>) b;
            if (x.size() != y.size()) return Integer.compare(x.size(), y.size());
            for (int i = 0; i < x.size(); i++) {
                int c = compareData(x.get(i), y.get(i));
                if (c != 0) return c;
            }
            return 0;
        }
        if (a instanceof Map<?, ?> x) {
            Map<?, ?> y = (Map<?, ?>) b;
            if (x.size() != y.size()) return Integer.compare(x.size(), y.size());
            List<String> kx = new ArrayList<>((java.util.Set<String>) x.keySet()), ky = new ArrayList<>((java.util.Set<String>) y.keySet());
            // postgres walks keys and values together in jsonb key order
            kx.sort(KEY_ORDER); ky.sort(KEY_ORDER);
            for (int i = 0; i < kx.size(); i++) {
                int c = kx.get(i).compareTo(ky.get(i));
                if (c == 0) c = compareData(x.get(kx.get(i)), y.get(ky.get(i)));
                if (c != 0) return c;
            }
            return 0;
        }
        if (a == NULL) return 0;
        return ((Comparable) a).compareTo(b);
    }

    public static int compare(Json a, Json b) {
        Object x = normalize(a.data), y = normalize(b.data);
        return x.equals(y) ? 0 : compareData(x, y);
    }

    @Override public boolean equals(Object o) {
        return o instanceof Json j && j.kind == kind && normalize(j.data).equals(normalize(data));
    }

    @Override public int hashCode() { return normalize(data).hashCode(); }

    @Override public String toString() { return text(); }

    // containment

    @SuppressWarnings("unchecked")
    private static boolean containsData(Object a, Object b, boolean top) {
        if (a instanceof Map<?, ?> ma && b instanceof Map<?, ?> mb) {
            for (Map.Entry<String, Object> e : ((Map<String, Object>) mb).entrySet())
                if (!ma.containsKey(e.getKey()) || !containsData(ma.get(e.getKey()), e.getValue(), false)) return false;
            return true;
        }
        if (a instanceof List<?> la && b instanceof List<?> lb) {
            for (Object bv : lb) {
                boolean found = false;
                for (Object av : la) if (containsData(av, bv, false)) { found = true; break; }
                if (!found) return false;
            }
            return true;
        }
        if (top && a instanceof List<?> la && !(b instanceof Map) && !(b instanceof List)) {
            Object nb = normalize(b);
            for (Object av : la) if (normalize(av).equals(nb)) return true;
            return false;
        }
        if (a instanceof Map || a instanceof List || b instanceof Map || b instanceof List) return false;
        return normalize(a).equals(normalize(b));
    }

    public static boolean contains(Json a, Json b) { return containsData(a.data, b.data, true); }

    // access

    private static final Object ABSENT = new Object();

    private static Json wrap(Object data) { return data == null || data == ABSENT ? null : fromData(data); }

    private static int skipWs(String s, int i) {
        while (i < s.length() && Character.isWhitespace(s.charAt(i))) i++;
        return i;
    }

    private static int valueEnd(String s, int i) {
        char c = s.charAt(i);
        if (c == '"') return stringEnd(s, i);
        if (c == '{' || c == '[') {
            int j = i + 1, depth = 1;
            while (depth > 0) {
                char d = s.charAt(j);
                if (d == '"') { j = stringEnd(s, j); continue; }
                if (d == '{' || d == '[') depth++;
                else if (d == '}' || d == ']') depth--;
                j++;
            }
            return j;
        }
        int j = i;
        while (j < s.length() && ",}]".indexOf(s.charAt(j)) < 0 && !Character.isWhitespace(s.charAt(j))) j++;
        return j;
    }

    private static int stringEnd(String s, int i) {
        int j = i + 1;
        while (true) {
            char c = s.charAt(j);
            if (c == '\\') j += 2;
            else if (c == '"') return j + 1;
            else j++;
        }
    }

    /** the original text of an object member or array element of json text, null when absent */
    private static String memberText(String s, Object k) {
        int start = skipWs(s, 0);
        char open = s.charAt(start);
        int i = skipWs(s, start + 1), idx = 0;
        String found = null;
        while (i < s.length() && s.charAt(i) != '}' && s.charAt(i) != ']') {
            int vstart, vend;
            if (open == '{') {
                int keyEnd = valueEnd(s, i);
                Object key = new Parser(s.substring(i, keyEnd), Type.JSON).parseAll();
                vstart = skipWs(s, skipWs(s, keyEnd) + 1);
                vend = valueEnd(s, vstart);
                if (key.equals(k)) found = s.substring(vstart, vend);
            } else {
                vstart = i;
                vend = valueEnd(s, i);
                if (k instanceof Long l && l == idx) found = s.substring(vstart, vend);
            }
            int j = skipWs(s, vend);
            i = skipWs(s, j < s.length() && s.charAt(j) == ',' ? j + 1 : j);
            idx++;
        }
        return found;
    }

    private Json fieldData(Object k) {
        if (data instanceof Map<?, ?> m && k instanceof String) return wrap(m.containsKey(k) ? m.get(k) : ABSENT);
        if (data instanceof List<?> l && k instanceof Long n) {
            long i = n < 0 ? l.size() + n : n;
            return wrap(i >= 0 && i < l.size() ? l.get((int) i) : ABSENT);
        }
        if (!(data instanceof Map) && !(data instanceof List) && k instanceof Long n && (n == 0 || n == -1)) return wrap(data);
        return null;
    }

    /** a -> k: object field by text key, array element by integer index */
    public Json field(Object k) {
        if (k instanceof Integer i) k = (long) i;
        Json r = fieldData(k);
        if (r != null && kind == Type.JSON) {
            Object key = k;
            if (data instanceof List<?> l && k instanceof Long n && n < 0) key = l.size() + n;
            String t = memberText(text(), key);
            return new Json(Type.JSON, r.data, t != null ? t : dataText(r.data));
        }
        return r;
    }

    private static final Pattern INT = Pattern.compile("-?\\d+");

    public Json path(List<?> steps) {
        Json acc = this;
        for (Object step : steps) {
            if (acc == null || step == null) return null;
            String st = step.toString();
            acc = acc.field(acc.data instanceof List && INT.matcher(st).matches() ? (Object) Long.parseLong(st) : st);
        }
        return acc;
    }

    public static String asText(Json v) {
        if (v == null) return null;
        if (v.data == NULL) return null;
        if (v.data instanceof String s) return s;
        return dataText(v.data);
    }

    public String typeOf() {
        if (data instanceof Map) return "object";
        if (data instanceof List) return "array";
        if (data instanceof String) return "string";
        if (data instanceof Boolean) return "boolean";
        if (data == NULL) return "null";
        return "number";
    }

    // modification

    @SuppressWarnings("unchecked")
    public static Json concat(Json a, Json b) {
        if (a.data instanceof Map && b.data instanceof Map) {
            Map<String, Object> m = new HashMap<>((Map<String, Object>) a.data);
            m.putAll((Map<String, Object>) b.data);
            return fromData(m);
        }
        List<Object> out = new ArrayList<>();
        if (a.data instanceof List<?> l) out.addAll(l); else out.add(a.data);
        if (b.data instanceof List<?> l) out.addAll(l); else out.add(b.data);
        return fromData(out);
    }

    public Json removeKey(String k) {
        if (data instanceof Map<?, ?> m) {
            Map<String, Object> out = new HashMap<>();
            for (Map.Entry<?, ?> e : m.entrySet()) if (!e.getKey().equals(k)) out.put((String) e.getKey(), e.getValue());
            return fromData(out);
        }
        if (data instanceof List<?> l) {
            List<Object> out = new ArrayList<>();
            for (Object x : l) if (!k.equals(x)) out.add(x);
            return fromData(out);
        }
        throw SqlErr.of("22023", "cannot delete from scalar");
    }

    public Json removeIndex(long i) {
        if (data instanceof List<?> l) {
            int n = l.size();
            long idx = i < 0 ? n + i : i;
            if (idx < 0 || idx >= n) return this;
            List<Object> out = new ArrayList<>(l);
            out.remove((int) idx);
            return fromData(out);
        }
        if (data instanceof Map) throw SqlErr.of("22023", "cannot delete from object using integer index");
        throw SqlErr.of("22023", "cannot delete from scalar");
    }

    public boolean hasKey(String k) {
        if (data instanceof Map<?, ?> m) return m.containsKey(k);
        if (data instanceof List<?> l) return l.contains(k);
        return k.equals(data);
    }

    private static int arrayIndex(String step, int n) {
        long i;
        try { i = Long.parseLong(step); } catch (NumberFormatException e) { throw SqlErr.of("22P02", "path element is not an integer: %s", step); }
        return (int) (i < 0 ? n + i : i);
    }

    interface Leaf { Object apply(Object container, String step); }

    @SuppressWarnings("unchecked")
    private static Object updatePath(Object data, List<String> steps, Leaf f) {
        if (steps.size() == 1) return f.apply(data, steps.get(0));
        String step = steps.get(0);
        List<String> rest = steps.subList(1, steps.size());
        if (data instanceof Map<?, ?> m) {
            if (!m.containsKey(step)) return data;
            Map<String, Object> out = new HashMap<>((Map<String, Object>) m);
            out.put(step, updatePath(m.get(step), rest, f));
            return out;
        }
        if (data instanceof List<?> l) {
            int i = arrayIndex(step, l.size());
            if (i < 0 || i >= l.size()) return data;
            List<Object> out = new ArrayList<>(l);
            out.set(i, updatePath(l.get(i), rest, f));
            return out;
        }
        return data;
    }

    private static List<String> strings(List<?> steps) {
        List<String> out = new ArrayList<>();
        for (Object s : steps) out.add(s == null ? null : s.toString());
        return out;
    }

    private boolean collection() { return data instanceof Map || data instanceof List; }

    @SuppressWarnings("unchecked")
    public Json deletePath(List<?> steps) {
        if (!collection()) throw SqlErr.of("22023", "cannot delete path in scalar");
        if (steps.isEmpty()) return this;
        return fromData(updatePath(data, strings(steps), (c, step) -> {
            if (c instanceof Map<?, ?> m) {
                Map<String, Object> out = new HashMap<>((Map<String, Object>) m);
                out.remove(step);
                return out;
            }
            if (c instanceof List<?> l) {
                int i = arrayIndex(step, l.size());
                if (i < 0 || i >= l.size()) return c;
                List<Object> out = new ArrayList<>(l);
                out.remove(i);
                return out;
            }
            return c;
        }));
    }

    @SuppressWarnings("unchecked")
    public Json setPath(List<?> steps, Json value, boolean create) {
        if (!collection()) throw SqlErr.of("22023", "cannot set path in scalar");
        if (steps.isEmpty()) return this;
        return fromData(updatePath(data, strings(steps), (c, step) -> {
            if (c instanceof Map<?, ?> m) {
                if (!create && !m.containsKey(step)) return c;
                Map<String, Object> out = new HashMap<>((Map<String, Object>) m);
                out.put(step, value.data);
                return out;
            }
            if (c instanceof List<?> l) {
                int n = l.size(), i = arrayIndex(step, n);
                List<Object> out = new ArrayList<>(l);
                if (i >= 0 && i < n) out.set(i, value.data);
                else if (!create) return c;
                else if (i < 0) out.add(0, value.data);
                else out.add(value.data);
                return out;
            }
            return c;
        }));
    }

    @SuppressWarnings("unchecked")
    public Json insertPath(List<?> steps, Json value, boolean after) {
        if (!collection()) throw SqlErr.of("22023", "cannot set path in scalar");
        return fromData(updatePath(data, strings(steps), (c, step) -> {
            if (c instanceof Map<?, ?> m) {
                if (m.containsKey(step)) throw SqlErr.of("22023", "cannot replace existing key");
                Map<String, Object> out = new HashMap<>((Map<String, Object>) m);
                out.put(step, value.data);
                return out;
            }
            if (c instanceof List<?> l) {
                int n = l.size(), i = arrayIndex(step, n);
                if (after) i++;
                i = Math.max(0, Math.min(n, i));
                List<Object> out = new ArrayList<>(l);
                out.add(i, value.data);
                return out;
            }
            return c;
        }));
    }

    @SuppressWarnings("unchecked")
    private static Object strip(Object x) {
        if (x instanceof Map<?, ?> m) {
            Map<String, Object> out = new HashMap<>();
            for (Map.Entry<String, Object> e : ((Map<String, Object>) m).entrySet())
                if (e.getValue() != NULL) out.put(e.getKey(), strip(e.getValue()));
            return out;
        }
        if (x instanceof List<?> l) {
            List<Object> out = new ArrayList<>();
            for (Object y : l) out.add(strip(y));
            return out;
        }
        return x;
    }

    public Json stripNulls() {
        Object d = strip(data);
        return kind == Type.JSON ? new Json(Type.JSON, d, dataText(d)) : fromData(d);
    }

    @SuppressWarnings("unchecked")
    private static void pretty(StringBuilder sb, Object x, int depth) {
        if (x instanceof Map<?, ?> mm && !mm.isEmpty()) {
            Map<String, Object> m = (Map<String, Object>) mm;
            sb.append("{\n");
            boolean first = true;
            for (String k : sortedKeys(m)) {
                if (!first) sb.append(",\n");
                first = false;
                sb.append("    ".repeat(depth + 1));
                writeString(sb, k);
                sb.append(": ");
                pretty(sb, m.get(k), depth + 1);
            }
            sb.append('\n').append("    ".repeat(depth)).append('}');
        } else if (x instanceof List<?> l && !l.isEmpty()) {
            sb.append("[\n");
            for (int i = 0; i < l.size(); i++) {
                if (i > 0) sb.append(",\n");
                sb.append("    ".repeat(depth + 1));
                pretty(sb, l.get(i), depth + 1);
            }
            sb.append('\n').append("    ".repeat(depth)).append(']');
        } else writeData(sb, x);
    }

    public String pretty() {
        StringBuilder sb = new StringBuilder();
        pretty(sb, data, 0);
        return sb.toString();
    }

    /** converts a sql value into json data */
    public static Object toData(Object v) {
        if (v == null) return NULL;
        if (v instanceof Json j) return j.data;
        if (v instanceof String || v instanceof Boolean || v instanceof BigDecimal) return v;
        if (v instanceof Integer || v instanceof Long || v instanceof Short) return BigDecimal.valueOf(((Number) v).longValue());
        if (v instanceof Double || v instanceof Float) return new BigDecimal(v.toString());
        if (v instanceof List<?> l) {
            List<Object> out = new ArrayList<>();
            for (Object x : l) out.add(toData(x));
            return out;
        }
        return v.toString();
    }
}
