package io.github.sirmspencer.phogres;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.RoundingMode;
import java.sql.Timestamp;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.OffsetDateTime;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.regex.Pattern;

/** stored value representation: the classes pgjdbc returns from getObject. arrays are java.util.List */
public final class Values {
    private Values() {}

    /** enum labels of the db being executed against: name -> label -> position */
    public static final ThreadLocal<Map<String, Map<String, Integer>>> ENUMS = ThreadLocal.withInitial(Map::of);

    /** clojure's BigInt (a literal like 1N), recognized by name so pg-tester needs no clojure classes */
    static boolean isClojureBigInt(Object v) { return v != null && "clojure.lang.BigInt".equals(v.getClass().getName()); }

    public static Type valueType(Object v) {
        if (v == null) return Type.UNKNOWN;
        if (v instanceof Integer) return Type.INT4;
        if (v instanceof Short || v instanceof Byte) return Type.INT2;
        if (v instanceof Long) return Type.INT8;
        if (v instanceof BigDecimal || v instanceof BigInteger || isClojureBigInt(v)) return Type.NUMERIC;
        if (v instanceof Double) return Type.FLOAT8;
        if (v instanceof Float) return Type.FLOAT4;
        if (v instanceof String) return Type.VARCHAR;
        if (v instanceof Boolean) return Type.BOOL;
        if (v instanceof UUID) return Type.UUID;
        if (v instanceof Timestamp || v instanceof LocalDateTime) return Type.TIMESTAMP;
        if (v instanceof OffsetDateTime || v instanceof ZonedDateTime || v instanceof Instant) return Type.TIMESTAMPTZ;
        if (v instanceof java.sql.Date || v instanceof LocalDate) return Type.DATE;
        if (v instanceof Json j) return j.kind;
        if (v instanceof Interval) return Type.INTERVAL;
        if (v instanceof TextSearch.TsVector) return Type.TSVECTOR;
        if (v instanceof TextSearch.TsQuery) return Type.TSQUERY;
        if (v instanceof Bytes) return Type.BYTEA;
        if (v instanceof List<?> l) {
            for (Object x : flatten(l)) if (x != null) return Type.arrayOf(valueType(x));
            return Type.arrayOf(Type.TEXT);
        }
        throw SqlErr.of("07006", "Can't infer the SQL type to use for an instance of %s. Use setObject() with an explicit Types value to specify the type to use.", v.getClass().getName());
    }

    public static List<Object> flatten(List<?> l) {
        List<Object> out = new ArrayList<>();
        for (Object x : l) {
            if (x instanceof List<?> inner) out.addAll(flatten(inner)); else out.add(x);
        }
        return out;
    }

    public static boolean assignable(Type src, Type target) {
        return src == Type.UNKNOWN || target.isString() || java.util.Objects.equals(src.category, target.category);
    }

    private static SqlErr invalid(Type t, Object v) {
        // date and time input errors have their own sqlstate
        String state = t == Type.TIMESTAMP || t == Type.TIMESTAMPTZ || t == Type.DATE ? "22007" : "22P02";
        return SqlErr.of(state, "invalid input syntax for type %s: \"%s\"", t.pgName, v);
    }

    private static SqlErr mismatch(Type t, Object v) {
        return SqlErr.of("42846", "cannot cast type %s to %s", valueType(v).pgName, t.pgName);
    }

    private static Object toInteger(Type t, Object v) {
        BigInteger n;
        if (v instanceof String s) {
            try { n = new BigInteger(s.trim()); } catch (NumberFormatException e) { throw invalid(t, v); }
        } else if (v instanceof BigDecimal d) n = d.setScale(0, RoundingMode.HALF_UP).toBigInteger();
        else if (v instanceof Double || v instanceof Float) n = BigDecimal.valueOf(((Number) v).doubleValue()).setScale(0, RoundingMode.HALF_EVEN).toBigInteger();
        else if (v instanceof Integer || v instanceof Long || v instanceof Short || v instanceof Byte) n = BigInteger.valueOf(((Number) v).longValue());
        else if (v instanceof BigInteger b) n = b;
        else if (isClojureBigInt(v)) n = new BigInteger(v.toString());
        else if (v instanceof Boolean b) n = b ? BigInteger.ONE : BigInteger.ZERO;
        else throw mismatch(t, v);
        long lo, hi;
        if (t == Type.INT2) { lo = Short.MIN_VALUE; hi = Short.MAX_VALUE; }
        else if (t == Type.INT4) { lo = Integer.MIN_VALUE; hi = Integer.MAX_VALUE; }
        else { lo = Long.MIN_VALUE; hi = Long.MAX_VALUE; }
        if (n.compareTo(BigInteger.valueOf(lo)) < 0 || n.compareTo(BigInteger.valueOf(hi)) > 0)
            throw SqlErr.of("22003", "%s out of range", t.pgName);
        return t == Type.INT8 ? (Object) n.longValue() : (Object) n.intValue();
    }

    public static BigDecimal toNumeric(Object v, int[] args) {
        BigDecimal d;
        if (v instanceof BigDecimal b) d = b;
        else if (v instanceof String s) {
            try { d = new BigDecimal(s.trim()); } catch (NumberFormatException e) { throw invalid(Type.NUMERIC, v); }
        } else if (v instanceof Double || v instanceof Float) d = BigDecimal.valueOf(((Number) v).doubleValue());
        else if (v instanceof Integer || v instanceof Long || v instanceof Short || v instanceof Byte) d = BigDecimal.valueOf(((Number) v).longValue());
        else if (v instanceof BigInteger b) d = new BigDecimal(b);
        else if (isClojureBigInt(v)) d = new BigDecimal(v.toString());
        else throw mismatch(Type.NUMERIC, v);
        if (d.scale() < 0) d = d.setScale(0);
        if (args != null && args.length > 0) {
            int precision = args[0];
            int scale = args.length > 1 ? args[1] : 0;
            d = d.setScale(scale, RoundingMode.HALF_UP);
            if (d.precision() - d.scale() > precision - scale) throw SqlErr.of("22003", "numeric field overflow");
        }
        return d;
    }

    private static Object toFloat(Type t, Object v) {
        double d;
        if (v instanceof Number n) d = n.doubleValue();
        else if (v instanceof String s) {
            try { d = Double.parseDouble(s.trim()); } catch (NumberFormatException e) { throw invalid(t, v); }
        } else throw mismatch(t, v);
        return t == Type.FLOAT4 ? (Object) (float) d : (Object) d;
    }

    private static int codePoints(String s) { return s.codePointCount(0, s.length()); }

    private static String toStringValue(Type t, Object v, int[] args) {
        String s = textForm(v);
        Integer limit = args != null && args.length > 0 ? args[0] : null;
        if (t == Type.TEXT || (t == Type.VARCHAR && limit == null)) return s;
        int lim = limit == null ? 1 : limit;
        int len = codePoints(s);
        if (len > lim) {
            int cut = s.offsetByCodePoints(0, lim);
            if (s.substring(cut).isBlank()) s = s.substring(0, cut);
            else throw SqlErr.of("22001", "value too long for type %s(%d)", t.pgName, lim);
        }
        if (t == Type.BPCHAR) s = s + " ".repeat(lim - codePoints(s));
        return s;
    }

    private static Boolean toBool(Object v) {
        if (v instanceof Boolean b) return b;
        if (v instanceof Integer || v instanceof Long || v instanceof Short) return ((Number) v).longValue() != 0;
        if (v instanceof String s) {
            switch (s.trim().toLowerCase()) {
                case "t", "true", "y", "yes", "on", "1": return true;
                case "f", "false", "n", "no", "off", "0": return false;
                default: throw invalid(Type.BOOL, v);
            }
        }
        throw mismatch(Type.BOOL, v);
    }

    private static final Pattern HEX32 = Pattern.compile("[0-9a-fA-F]{32}");

    private static UUID toUuid(Object v) {
        if (v instanceof UUID u) return u;
        if (v instanceof String s) {
            String hex = s.trim().replaceAll("[{}-]", "");
            if (HEX32.matcher(hex).matches())
                return new UUID(Long.parseUnsignedLong(hex.substring(0, 16), 16), Long.parseUnsignedLong(hex.substring(16), 16));
            throw invalid(Type.UUID, v);
        }
        throw mismatch(Type.UUID, v);
    }

    static Timestamp roundMicros(Timestamp ts) {
        if (ts.getNanos() % 1000 == 0) return ts;
        return Timestamp.from(ts.toInstant().plusNanos(500).truncatedTo(ChronoUnit.MICROS));
    }

    private static final Pattern DATE_SPACE = Pattern.compile("^(\\d{4}-\\d{2}-\\d{2}) ");
    private static final Pattern OFFSET_SPACE = Pattern.compile("(T[\\d:.]+)\\s+([+-]\\d{2}(?::?\\d{2})?)$");
    private static final Pattern SHORT_OFFSET = Pattern.compile("(T[\\d:.]+[+-]\\d{2})$");

    private static final Map<String, Integer> ZONE_ABBREVIATIONS = Map.ofEntries(
        Map.entry("utc", 0), Map.entry("ut", 0), Map.entry("gmt", 0), Map.entry("z", 0),
        Map.entry("est", -5), Map.entry("edt", -4), Map.entry("cst", -6), Map.entry("cdt", -5),
        Map.entry("mst", -7), Map.entry("mdt", -6), Map.entry("pst", -8), Map.entry("pdt", -7));

    private static final Map<String, Integer> MONTHS = Map.ofEntries(
        Map.entry("jan", 1), Map.entry("feb", 2), Map.entry("mar", 3), Map.entry("apr", 4),
        Map.entry("may", 5), Map.entry("jun", 6), Map.entry("jul", 7), Map.entry("aug", 8),
        Map.entry("sep", 9), Map.entry("oct", 10), Map.entry("nov", 11), Map.entry("dec", 12));

    private static final Pattern WRITTEN_DATETIME = Pattern.compile(
        "(?i)(?:[a-z]{3}[a-z]*,?\\s+)?([a-z]{3})[a-z]*\\.?\\s+(\\d{1,2}),?\\s+(\\d{1,2}):(\\d{2})(?::(\\d{2})(?:\\.(\\d{1,9}))?)?\\s+(?:([a-z]+)\\s+)?(\\d{4})(?:\\s+([a-z]+))?");

    /** text in the form java.util.Date.toString and postgres's Postgres DateStyle print:
     *  [Dow] Mon DD HH:MM[:SS[.fff]] [zone] YYYY [zone] */
    private static Object parseWrittenDatetime(String s) {
        var m = WRITTEN_DATETIME.matcher(s.trim());
        if (!m.matches()) return null;
        Integer month = MONTHS.get(m.group(1).toLowerCase());
        String zone1 = m.group(7), zone2 = m.group(9);
        String zone = zone1 != null ? zone1 : zone2;
        Integer offset = zone == null ? null : ZONE_ABBREVIATIONS.get(zone.toLowerCase());
        if (month == null || (zone != null && offset == null) || (zone1 != null && zone2 != null)) return null;
        int nanos = m.group(6) == null ? 0 : Integer.parseInt((m.group(6) + "00000000").substring(0, 9));
        try {
            LocalDateTime local = LocalDateTime.of(Integer.parseInt(m.group(8)), month, Integer.parseInt(m.group(2)),
                Integer.parseInt(m.group(3)), Integer.parseInt(m.group(4)),
                m.group(5) == null ? 0 : Integer.parseInt(m.group(5)), nanos);
            return offset == null ? local : OffsetDateTime.of(local, java.time.ZoneOffset.ofHours(offset));
        } catch (java.time.DateTimeException e) {
            return null;
        }
    }

    static Object parseDatetime(Type t, String s0) {
        String s = s0.trim();
        s = DATE_SPACE.matcher(s).replaceFirst("$1T");
        s = OFFSET_SPACE.matcher(s).replaceFirst("$1$2");
        s = SHORT_OFFSET.matcher(s).replaceAll("$1:00");
        Object written = parseWrittenDatetime(s);
        if (written != null) return written;
        try { return OffsetDateTime.parse(s); } catch (DateTimeParseException e) { /* next */ }
        try { return LocalDateTime.parse(s); } catch (DateTimeParseException e) { /* next */ }
        try { return LocalDate.parse(s); } catch (DateTimeParseException e) { /* next */ }
        throw invalid(t, s);
    }

    private static Timestamp toTimestamp(Type t, Object v) {
        if (v instanceof String s) v = parseDatetime(t, s);
        Timestamp ts;
        if (v instanceof Timestamp x) ts = x;
        else if (v instanceof Instant i) ts = Timestamp.from(i);
        else if (v instanceof OffsetDateTime o) ts = t == Type.TIMESTAMP ? Timestamp.valueOf(o.toLocalDateTime()) : Timestamp.from(o.toInstant());
        else if (v instanceof ZonedDateTime z) ts = Timestamp.from(z.toInstant());
        else if (v instanceof LocalDateTime l) ts = Timestamp.valueOf(l);
        else if (v instanceof java.sql.Date d) ts = Timestamp.valueOf(d.toLocalDate().atStartOfDay());
        else if (v instanceof LocalDate d) ts = Timestamp.valueOf(d.atStartOfDay());
        else throw mismatch(t, v);
        return roundMicros(ts);
    }

    private static java.sql.Date toDate(Object v) {
        if (v instanceof String s) {
            v = parseDatetime(Type.DATE, s);
            // date input ignores a written time zone
            if (v instanceof OffsetDateTime o) v = o.toLocalDate();
        }
        if (v instanceof java.sql.Date d) return d;
        if (v instanceof LocalDate d) return java.sql.Date.valueOf(d);
        if (v instanceof Timestamp ts) return java.sql.Date.valueOf(ts.toLocalDateTime().toLocalDate());
        if (v instanceof LocalDateTime l) return java.sql.Date.valueOf(l.toLocalDate());
        if (v instanceof OffsetDateTime o) return java.sql.Date.valueOf(o.atZoneSameInstant(ZoneId.systemDefault()).toLocalDate());
        if (v instanceof ZonedDateTime z) return java.sql.Date.valueOf(z.withZoneSameInstant(ZoneId.systemDefault()).toLocalDate());
        if (v instanceof Instant i) return java.sql.Date.valueOf(LocalDate.ofInstant(i, ZoneId.systemDefault()));
        throw mismatch(Type.DATE, v);
    }

    /** converts v to the stored representation of type t. args are type modifiers, e.g. {10, 2} */
    public static Object coerce(Object v, Type t, int[] args) {
        if (v == null) return null;
        if (t == Type.UNKNOWN || t == Type.DYNAMIC) return v;
        if (t == Type.INT2 || t == Type.INT4 || t == Type.INT8) {
            if (t == Type.INT4 && v instanceof Integer) return v;
            if (t == Type.INT8 && v instanceof Long) return v;
            return toInteger(t, v);
        }
        if (t == Type.NUMERIC) return toNumeric(v, args);
        if (t == Type.FLOAT4 || t == Type.FLOAT8) return toFloat(t, v);
        if (t == Type.TEXT || t == Type.VARCHAR || t == Type.BPCHAR) {
            if (v instanceof String s && (t == Type.TEXT || args == null)) return s;
            return toStringValue(t, v, args);
        }
        if (t == Type.BOOL) return toBool(v);
        if (t == Type.UUID) return toUuid(v);
        if (t == Type.TIMESTAMP || t == Type.TIMESTAMPTZ) return toTimestamp(t, v);
        if (t == Type.DATE) return toDate(v);
        if (t == Type.JSON || t == Type.JSONB) {
            if (v instanceof Json j) return j.convert(t);
            if (v instanceof String s) return Json.parse(t, s);
            throw mismatch(t, v);
        }
        if (t == Type.INTERVAL) {
            if (v instanceof Interval) return v;
            if (v instanceof String s) return Interval.parse(s);
            throw mismatch(t, v);
        }
        if (t == Type.TSVECTOR) {
            if (v instanceof TextSearch.TsVector) return v;
            if (v instanceof String s) return TextSearch.parseTsvector(s);
            throw mismatch(t, v);
        }
        if (t == Type.TSQUERY) {
            if (v instanceof TextSearch.TsQuery) return v;
            if (v instanceof String s) return TextSearch.parseTsquery(s, false);
            throw mismatch(t, v);
        }
        if (t == Type.BYTEA) {
            if (v instanceof Bytes) return v;
            throw mismatch(t, v);
        }
        if (t.isArray()) return toArray(t, v, args);
        if (t.enumName != null) {
            Map<String, Integer> labels = ENUMS.get().get(t.enumName);
            if (labels == null) throw SqlErr.of("42704", "type \"%s\" does not exist", t.enumName);
            if (!(v instanceof String s)) throw mismatch(t, v);
            if (labels.containsKey(s)) return s;
            throw SqlErr.of("22P02", "invalid input value for enum %s: \"%s\"", Names.display(t.enumName), v);
        }
        throw SqlErr.of("42704", "type \"%s\" does not exist", t.key);
    }

    private static final Object NULL_ELEMENT = new Object();

    private static Object toArray(Type t, Object v, int[] args) {
        List<?> parsed;
        if (v instanceof List<?> l) parsed = l;
        else if (v instanceof String s) parsed = parseArray(s);
        else throw mismatch(t, v);
        return convertElements(parsed, t.elem, args);
    }

    private static List<Object> convertElements(List<?> xs, Type elem, int[] args) {
        List<Object> out = new ArrayList<>(xs.size());
        for (Object x : xs) {
            if (x == null || x == NULL_ELEMENT) out.add(null);
            else if (x instanceof List<?> inner) out.add(convertElements(inner, elem, args));
            else out.add(coerce(x, elem, args));
        }
        return java.util.Collections.unmodifiableList(out);
    }

    /** postgres array literal text into nested lists of strings */
    static List<Object> parseArray(String s) {
        int[] pos = {0};
        List<Object> v = arrayLiteral(s, pos);
        skipWs(s, pos);
        if (pos[0] < s.length()) throw malformed(s);
        return v;
    }

    private static SqlErr malformed(String s) {
        return SqlErr.of("22P02", "malformed array literal: \"%s\"", s);
    }

    private static void skipWs(String s, int[] pos) {
        while (pos[0] < s.length() && Character.isWhitespace(s.charAt(pos[0]))) pos[0]++;
    }

    private static List<Object> arrayLiteral(String s, int[] pos) {
        skipWs(s, pos);
        if (pos[0] >= s.length() || s.charAt(pos[0]) != '{') throw malformed(s);
        pos[0]++;
        skipWs(s, pos);
        List<Object> acc = new ArrayList<>();
        if (pos[0] < s.length() && s.charAt(pos[0]) == '}') { pos[0]++; return acc; }
        while (true) {
            acc.add(arrayElement(s, pos));
            skipWs(s, pos);
            if (pos[0] >= s.length()) throw malformed(s);
            char c = s.charAt(pos[0]++);
            if (c == '}') return acc;
            if (c != ',') throw malformed(s);
        }
    }

    private static Object arrayElement(String s, int[] pos) {
        skipWs(s, pos);
        if (pos[0] >= s.length()) throw malformed(s);
        char c = s.charAt(pos[0]);
        if (c == '{') return arrayLiteral(s, pos);
        if (c == '"') {
            pos[0]++;
            StringBuilder sb = new StringBuilder();
            while (true) {
                if (pos[0] >= s.length()) throw malformed(s);
                char x = s.charAt(pos[0]++);
                if (x == '"') return sb.toString();
                if (x == '\\') {
                    if (pos[0] >= s.length()) throw malformed(s);
                    sb.append(s.charAt(pos[0]++));
                } else sb.append(x);
            }
        }
        int start = pos[0];
        while (pos[0] < s.length() && s.charAt(pos[0]) != ',' && s.charAt(pos[0]) != '}') pos[0]++;
        String raw = s.substring(start, pos[0]).trim();
        if (raw.isEmpty()) throw malformed(s);
        if (raw.equalsIgnoreCase("null")) return NULL_ELEMENT;
        return raw;
    }

    // text output

    private static final DateTimeFormatter TS_SECONDS = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss");

    public static String timestampText(LocalDateTime l) {
        int micros = l.getNano() / 1000;
        String s = l.format(TS_SECONDS);
        if (micros > 0) s += "." + String.format("%06d", micros).replaceAll("0+$", "");
        return s;
    }

    public static String timestamptzText(Timestamp ts) {
        ZonedDateTime z = ts.toInstant().atZone(ZoneId.systemDefault());
        int off = z.getOffset().getTotalSeconds();
        int a = Math.abs(off);
        String s = timestampText(z.toLocalDateTime()) + (off < 0 ? "-" : "+") + String.format("%02d", a / 3600);
        if (a % 3600 != 0) s += String.format(":%02d", (a % 3600) / 60);
        return s;
    }

    private static String elementText(Object v) {
        if (v instanceof Boolean b) return b ? "t" : "f";
        if (v instanceof Timestamp) {
            String s = v.toString();
            return s.endsWith(".0") ? s.substring(0, s.length() - 2) : s;
        }
        return textForm(v);
    }

    private static final Pattern NEEDS_QUOTE = Pattern.compile("[,{}\"\\\\\\s]");

    private static String quoteElement(String s) {
        if (s.isEmpty() || NEEDS_QUOTE.matcher(s).find() || s.equalsIgnoreCase("null"))
            return "\"" + s.replaceAll("([\"\\\\])", "\\\\$1") + "\"";
        return s;
    }

    /** postgres text output of a stored value */
    public static String textForm(Object v) {
        if (v instanceof Timestamp ts) return timestampText(ts.toLocalDateTime());
        if (v instanceof List<?> l) {
            StringBuilder sb = new StringBuilder("{");
            boolean first = true;
            for (Object x : l) {
                if (!first) sb.append(',');
                first = false;
                if (x == null) sb.append("NULL");
                else if (x instanceof List<?>) sb.append(textForm(x));
                else sb.append(quoteElement(elementText(x)));
            }
            return sb.append('}').toString();
        }
        if (v instanceof Json j) return j.text();
        if (v instanceof Interval i) return i.text();
        if (v instanceof Double d) return floatText(d, false);
        if (v instanceof Float f) return floatText(f, true);
        return String.valueOf(v);
    }

    /** postgres float output: shortest digits that read back the same, exponent form outside 1e-4 up to 1e15 (1e6 for float4) */
    static String floatText(double d, boolean single) {
        if (Double.isNaN(d)) return "NaN";
        if (Double.isInfinite(d)) return d > 0 ? "Infinity" : "-Infinity";
        if (d == 0) return 1 / d < 0 ? "-0" : "0";
        BigDecimal exact = new BigDecimal(d), digits = exact;
        for (int precision = 1; precision <= 17; precision++) {
            digits = exact.round(new java.math.MathContext(precision, RoundingMode.HALF_EVEN));
            if (single ? digits.floatValue() == (float) d : digits.doubleValue() == d) break;
        }
        digits = digits.stripTrailingZeros();
        int exponent = digits.precision() - digits.scale() - 1;
        if (exponent >= -4 && exponent < (single ? 6 : 15)) return digits.toPlainString();
        String unscaled = digits.unscaledValue().abs().toString();
        StringBuilder sb = new StringBuilder(digits.signum() < 0 ? "-" : "").append(unscaled.charAt(0));
        if (unscaled.length() > 1) sb.append('.').append(unscaled, 1, unscaled.length());
        return sb.append(exponent < 0 ? "e-" : "e+").append(String.format("%02d", Math.abs(exponent))).toString();
    }

    public static String regclassName(Object s) {
        if (s == null) return null;
        String[] parts = s.toString().trim().split("\\.(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)");
        String n = regclassPart(parts[parts.length - 1]);
        return parts.length > 1 ? regclassPart(parts[parts.length - 2]) + "." + n : n;
    }

    private static String regclassPart(String part) {
        if (part.length() > 1 && part.startsWith("\"") && part.endsWith("\""))
            return part.substring(1, part.length() - 1).replace("\"\"", "\"");
        return part.toLowerCase();
    }

    // comparison

    public static int compare(Object a, Object b) {
        if (a instanceof UUID x && b instanceof UUID y) {
            int c = Long.compareUnsigned(x.getMostSignificantBits(), y.getMostSignificantBits());
            return c != 0 ? c : Long.compareUnsigned(x.getLeastSignificantBits(), y.getLeastSignificantBits());
        }
        if (a instanceof List<?> x && b instanceof List<?> y) return compareLists(x, y);
        if (a instanceof Json x && b instanceof Json y) return Json.compare(x, y);
        if (a instanceof Interval x && b instanceof Interval y) return x.compareTo(y);
        if (a instanceof Number x && b instanceof Number y && a.getClass() != b.getClass()) return compareNumbers(x, y);
        @SuppressWarnings({"unchecked", "rawtypes"})
        int c = ((Comparable) a).compareTo(b);
        return c;
    }

    private static boolean nonFinite(Number n) {
        return (n instanceof Double || n instanceof Float) && !Double.isFinite(n.doubleValue());
    }

    public static int compareNumbers(Number x, Number y) {
        // nan sorts above every number and equals itself, as Double.compare does
        if (nonFinite(x) || nonFinite(y)) return Double.compare(x.doubleValue(), y.doubleValue());
        if (x instanceof BigDecimal || y instanceof BigDecimal || x instanceof Double || y instanceof Double || x instanceof Float || y instanceof Float)
            return toNumeric(x, null).compareTo(toNumeric(y, null));
        return Long.compare(x.longValue(), y.longValue());
    }

    public static int compareLists(List<?> a, List<?> b) {
        int n = Math.min(a.size(), b.size());
        for (int i = 0; i < n; i++) {
            Object x = a.get(i), y = b.get(i);
            int c = x == null && y == null ? 0 : x == null ? 1 : y == null ? -1 : compare(x, y);
            if (c != 0) return c;
        }
        return Integer.compare(a.size(), b.size());
    }

    /** normalizes a value so keys equal under postgres = are equal java values */
    public static Object indexKey(Object v) {
        if (v instanceof BigDecimal d) {
            BigDecimal s = d.stripTrailingZeros();
            if (s.scale() <= 0) {
                try { return s.longValueExact(); } catch (ArithmeticException e) { return s; }
            }
            return s;
        }
        if (v instanceof Integer || v instanceof Short) return ((Number) v).longValue();
        if (v instanceof Double || v instanceof Float) {
            double d = ((Number) v).doubleValue();
            return Double.isFinite(d) ? indexKey(BigDecimal.valueOf(d)) : v;
        }
        if (v instanceof List<?> l) {
            List<Object> out = new ArrayList<>(l.size());
            for (Object x : l) out.add(indexKey(x));
            return out;
        }
        if (v instanceof Json j) return j.normalizedKey();
        if (v instanceof Interval i) return i.compareKey();
        return v;
    }
}
