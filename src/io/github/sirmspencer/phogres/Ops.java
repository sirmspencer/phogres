package io.github.sirmspencer.phogres;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.RoundingMode;
import java.sql.Timestamp;
import java.time.LocalDateTime;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

/** operator semantics shared by the expression compiler and the executor */
final class Ops {
    private Ops() {}

    interface BinOp { Object apply(Object a, Object b); }

    record Arith(BinOp f, Type type) {}

    static final Comparator<Object> GENERIC = Values::compare;

    @SuppressWarnings({"unchecked", "rawtypes"})
    static final Comparator<Object> NATURAL = (a, b) -> {
        if (a.getClass() == b.getClass()) return ((Comparable) a).compareTo(b);
        if (a instanceof Number x && b instanceof Number y) return Values.compareNumbers(x, y);
        return Values.compare(a, b);
    };

    static final Comparator<Object> LISTS = (a, b) -> Values.compareLists((List<?>) a, (List<?>) b);
    static final Comparator<Object> INTERVALS = (a, b) -> ((Interval) a).compareTo((Interval) b);

    /** a compare function specialized to a static type */
    static Comparator<Object> comparatorFor(Type t, Db db) {
        if (t.category == null) return GENERIC;
        switch (t.category) {
            case "numeric": case "string": case "bool": case "datetime": return NATURAL;
            case "array": return LISTS;
            case "interval": return INTERVALS;
            default:
                if (t.enumName != null) {
                    EnumDef e = db == null ? null : db.enumDef(t.enumName);
                    Map<String, Integer> positions = e == null ? Map.of() : e.positions;
                    return (a, b) -> Integer.compare(positions.getOrDefault((String) a, -1), positions.getOrDefault((String) b, -1));
                }
                return GENERIC;
        }
    }

    static boolean unknown(Type t) { return t == Type.UNKNOWN || t == Type.DYNAMIC; }

    static SqlErr noOperator(Type l, String op, Type r) {
        return SqlErr.of("42883", "operator does not exist: %s %s %s", l.pgName, op, r.pgName);
    }

    /** makes two non-null values comparable. unknown literals take the other side's type */
    static Object[] align(Object a, Type at, Object b, Type bt, String op) {
        boolean as = at == Type.UNKNOWN || at.isString(), bs = bt == Type.UNKNOWN || bt.isString();
        if ((at == Type.BPCHAR || bt == Type.BPCHAR) && as && bs) return new Object[]{rtrim((String) a), rtrim((String) b)};
        if (at == Type.UNKNOWN && bt == Type.UNKNOWN) return new Object[]{a, b};
        if (at == Type.UNKNOWN && bt.isString()) return new Object[]{a, b};
        if (bt == Type.UNKNOWN && at.isString()) return new Object[]{a, b};
        if (at == Type.UNKNOWN) return new Object[]{Values.coerce(a, bt, null), b};
        if (bt == Type.UNKNOWN) return new Object[]{a, Values.coerce(b, at, null)};
        if (!java.util.Objects.equals(at.category, bt.category)) throw noOperator(at, op, bt);
        if (at.isDatetime() && a.getClass() != b.getClass())
            return new Object[]{Values.coerce(a, Type.TIMESTAMP, null), Values.coerce(b, Type.TIMESTAMP, null)};
        return new Object[]{a, b};
    }

    static String rtrim(String s) {
        int i = s.length();
        while (i > 0 && Character.isWhitespace(s.charAt(i - 1))) i--;
        return s.substring(0, i);
    }

    static boolean test(String op, int c) {
        switch (op) {
            case "=": return c == 0;
            case "<>": return c != 0;
            case "<": return c < 0;
            case ">": return c > 0;
            case "<=": return c <= 0;
            case ">=": return c >= 0;
            default: throw SqlErr.unsupported("operator %s", op);
        }
    }

    static Boolean and(Object a, Object b) {
        if (Boolean.FALSE.equals(a) || Boolean.FALSE.equals(b)) return false;
        if (a == null || b == null) return null;
        return true;
    }

    static Boolean or(Object a, Object b) {
        if (Boolean.TRUE.equals(a) || Boolean.TRUE.equals(b)) return true;
        if (a == null || b == null) return null;
        return false;
    }

    static Object negate(Object v) {
        if (v instanceof Integer i) return -i;
        if (v instanceof Long l) {
            try { return Math.negateExact(l); } catch (ArithmeticException e) { throw SqlErr.of("22003", "bigint out of range"); }
        }
        if (v instanceof BigDecimal d) return d.negate();
        if (v instanceof Double d) return -d;
        if (v instanceof Float f) return -f;
        if (v instanceof Interval i) return i.negate();
        throw SqlErr.of("42883", "operator does not exist: - %s", Values.valueType(v).pgName);
    }

    /** the type postgres resolves several expression types to, e.g. CASE branches or COALESCE args */
    static Type commonType(String what, List<Type> ts0) {
        Set<Type> set = new LinkedHashSet<>();
        for (Type t : ts0) if (!unknown(t)) set.add(t);
        List<Type> ts = new ArrayList<>(set);
        if (ts.isEmpty()) return Type.UNKNOWN;
        if (ts.size() == 1) return ts.get(0);
        if (all(ts, "numeric")) {
            if (ts.contains(Type.FLOAT4) || ts.contains(Type.FLOAT8)) return Type.FLOAT8;
            if (ts.contains(Type.NUMERIC)) return Type.NUMERIC;
            Type best = ts.get(0);
            for (Type t : ts) if (t.intRank > best.intRank) best = t;
            return best;
        }
        if (all(ts, "string")) return Type.TEXT;
        if (all(ts, "datetime")) return ts.contains(Type.TIMESTAMPTZ) ? Type.TIMESTAMPTZ : Type.TIMESTAMP;
        throw SqlErr.of("42804", "%s types %s and %s cannot be matched", what, ts.get(0).pgName, ts.get(1).pgName);
    }

    private static boolean all(List<Type> ts, String cat) {
        for (Type t : ts) if (!cat.equals(t.category)) return false;
        return true;
    }

    /** converts a value of type from to type to */
    static Object conform(Object v, Type from, Type to) {
        if (v == null || from == to || to == Type.UNKNOWN) return v;
        return Values.coerce(v, to, null);
    }

    static SqlErr divisionByZero() { return SqlErr.of("22012", "division by zero"); }

    /** weight and first digit of a numeric in postgres's base-10000 representation */
    private static long[] nbaseHead(BigDecimal d0) {
        BigDecimal d = d0.abs();
        BigInteger ip = d.toBigInteger();
        if (d.signum() == 0) return new long[]{0, 0};
        if (ip.signum() > 0) {
            String s = ip.toString();
            int n = s.length(), r = n % 4, lead = r == 0 ? 4 : r;
            return new long[]{(n - 1) / 4, Long.parseLong(s.substring(0, lead))};
        }
        String frac = d.toPlainString().substring(2);
        int pad = Math.floorMod(-frac.length(), 4);
        frac = frac + "0".repeat(pad);
        for (int i = 0; i < frac.length() / 4; i++) {
            long g = Long.parseLong(frac.substring(i * 4, i * 4 + 4));
            if (g > 0) return new long[]{-(i + 1), g};
        }
        return new long[]{0, 0};
    }

    /** postgres select_div_scale: keeps at least 16 significant digits */
    static int divisionScale(BigDecimal a, BigDecimal b) {
        long[] h1 = nbaseHead(a), h2 = nbaseHead(b);
        long qweight = h1[0] - h2[0];
        if (h1[1] <= h2[1]) qweight--;
        long s = 16 - qweight * 4;
        s = Math.max(s, Math.max(Math.max(a.scale(), b.scale()), 0));
        return (int) Math.min(s, 1000);
    }

    static Object integerArith(String o, Type t, Object a0, Object b0) {
        long a = ((Number) a0).longValue(), b = ((Number) b0).longValue(), r;
        try {
            switch (o) {
                case "+": r = Math.addExact(a, b); break;
                case "-": r = Math.subtractExact(a, b); break;
                case "*": r = Math.multiplyExact(a, b); break;
                case "/": if (b == 0) throw divisionByZero(); if (a == Long.MIN_VALUE && b == -1) throw new ArithmeticException(); r = a / b; break;
                case "%": if (b == 0) throw divisionByZero(); r = b == -1 ? 0 : a % b; break;
                default: throw SqlErr.unsupported("operator %s", o);
            }
        } catch (ArithmeticException e) {
            throw SqlErr.of("22003", "%s out of range", t.pgName);
        }
        if (t == Type.INT8) return r;
        return Values.coerce(r, t, null);
    }

    static BigDecimal numericArith(String o, BigDecimal a, BigDecimal b) {
        switch (o) {
            case "+": return a.add(b);
            case "-": return a.subtract(b);
            case "*": return a.multiply(b);
            case "/": if (b.signum() == 0) throw divisionByZero(); return a.divide(b, divisionScale(a, b), RoundingMode.HALF_UP);
            case "%": if (b.signum() == 0) throw divisionByZero(); return a.remainder(b);
            default: throw SqlErr.unsupported("operator %s", o);
        }
    }

    static Object floatArith(String o, Type t, Object a0, Object b0) {
        double a = ((Number) a0).doubleValue(), b = ((Number) b0).doubleValue(), r;
        switch (o) {
            case "+": r = a + b; break;
            case "-": r = a - b; break;
            case "*": r = a * b; break;
            case "/": if (b == 0) throw divisionByZero(); r = a / b; break;
            case "%": throw SqlErr.of("42883", "operator does not exist: %s %% %s", t.pgName, t.pgName);
            default: throw SqlErr.unsupported("operator %s", o);
        }
        return t == Type.FLOAT4 ? (Object) (float) r : (Object) r;
    }

    static java.sql.Date datePlusDays(Object d, long n) {
        return java.sql.Date.valueOf(((java.sql.Date) d).toLocalDate().plusDays(n));
    }

    static LocalDateTime localTime(Object v) {
        return ((Timestamp) Values.coerce(v, Type.TIMESTAMP, null)).toLocalDateTime();
    }

    static java.time.Instant instant(Object v) {
        return ((Timestamp) Values.coerce(v, Type.TIMESTAMPTZ, null)).toInstant();
    }

    static Object timestampPlus(Type t, Object ts, Interval iv) {
        if (t != Type.TIMESTAMPTZ) return Values.coerce(iv.addTo(localTime(ts)), t, null);
        // months and days keep the session zone's wall clock, the time part is exact
        java.time.ZonedDateTime zoned = instant(ts).atZone(java.time.ZoneId.systemDefault()).plusMonths(iv.months).plusDays(iv.days);
        return Values.coerce(Timestamp.from(zoned.toInstant().plus(iv.micros, ChronoUnit.MICROS)), t, null);
    }

    static Interval timestampMinus(Type lt, Type rt, Object a, Object b) {
        if (lt != Type.TIMESTAMPTZ && rt != Type.TIMESTAMPTZ) return Interval.between(localTime(a), localTime(b));
        long micros = ChronoUnit.MICROS.between(instant(b), instant(a));
        return new Interval(0, micros / Interval.MICROS_PER_DAY, micros % Interval.MICROS_PER_DAY);
    }

    private static boolean isTs(Type t) { return t == Type.TIMESTAMP || t == Type.TIMESTAMPTZ; }

    private static Interval iv(Object v, Type from) { return (Interval) conform(v, from, Type.INTERVAL); }

    /** datetime and interval arithmetic, null when the types don't apply */
    private static Arith intervalArith(String o, Type lt, Type rt, Type lt0, Type rt0) {
        boolean pm = o.equals("+") || o.equals("-"), minus = o.equals("-");
        boolean liv = lt == Type.INTERVAL, riv = rt == Type.INTERVAL;
        if (isTs(lt) && riv && pm) return new Arith((a, b) -> { Interval x = iv(b, rt0); return timestampPlus(lt, a, minus ? x.negate() : x); }, lt);
        if (liv && isTs(rt) && o.equals("+")) return new Arith((a, b) -> timestampPlus(rt, b, iv(a, lt0)), rt);
        if (lt == Type.DATE && riv && pm) return new Arith((a, b) -> { Interval x = iv(b, rt0); return timestampPlus(Type.TIMESTAMP, a, minus ? x.negate() : x); }, Type.TIMESTAMP);
        if (liv && rt == Type.DATE && o.equals("+")) return new Arith((a, b) -> timestampPlus(Type.TIMESTAMP, b, iv(a, lt0)), Type.TIMESTAMP);
        if (liv && riv && pm) return new Arith((a, b) -> { Interval x = iv(b, rt0); return iv(a, lt0).plus(minus ? x.negate() : x); }, Type.INTERVAL);
        if (liv && rt.isNumeric() && o.equals("*")) return new Arith((a, b) -> iv(a, lt0).times(Values.toNumeric(b, null)), Type.INTERVAL);
        if (lt.isNumeric() && riv && o.equals("*")) return new Arith((a, b) -> iv(b, rt0).times(Values.toNumeric(a, null)), Type.INTERVAL);
        if (liv && rt.isNumeric() && o.equals("/"))
            return new Arith((a, b) -> {
                if (((Number) b).doubleValue() == 0) throw divisionByZero();
                return iv(a, lt0).times(BigDecimal.ONE.divide(Values.toNumeric(b, null), java.math.MathContext.DECIMAL128));
            }, Type.INTERVAL);
        if (isTs(lt) && isTs(rt) && o.equals("-")) return new Arith((a, b) -> timestampMinus(lt, rt, a, b), Type.INTERVAL);
        return null;
    }

    /** the function and result type for o applied to operands of type lt and rt */
    static Arith arithFn(String o, Type lt0, Type rt0) {
        Type lt = resolveArith(o, lt0, rt0), rt = resolveArith(o, rt0, lt0);
        if (unknown(lt)) throw SqlErr.of("42725", "operator is not unique: unknown %s unknown", o);
        boolean pm = o.equals("+") || o.equals("-");
        if (lt.isNumeric() && rt.isNumeric()) {
            Type t = commonType("operator", List.of(lt, rt));
            BinOp op;
            if (t.intRank >= 0) op = (a, b) -> integerArith(o, t, a, b);
            else if (t == Type.NUMERIC) op = (a, b) -> numericArith(o, (BigDecimal) a, (BigDecimal) b);
            else op = (a, b) -> floatArith(o, t, a, b);
            if (lt0 == t && rt0 == t) return new Arith(op, t);
            return new Arith((a, b) -> op.apply(conform(a, lt0, t), conform(b, rt0, t)), t);
        }
        if (lt == Type.DATE && rt.intRank >= 0 && pm)
            return new Arith((a, b) -> { long n = ((Number) conform(b, rt0, rt)).longValue(); return datePlusDays(conform(a, lt0, Type.DATE), o.equals("-") ? -n : n); }, Type.DATE);
        if (lt.intRank >= 0 && rt == Type.DATE && o.equals("+"))
            return new Arith((a, b) -> datePlusDays(conform(b, rt0, Type.DATE), ((Number) conform(a, lt0, lt)).longValue()), Type.DATE);
        if (lt == Type.DATE && rt == Type.DATE && o.equals("-"))
            return new Arith((a, b) -> (int) ChronoUnit.DAYS.between(((java.sql.Date) conform(b, rt0, Type.DATE)).toLocalDate(),
                ((java.sql.Date) conform(a, lt0, Type.DATE)).toLocalDate()), Type.INT4);
        Arith ia = intervalArith(o, lt, rt, lt0, rt0);
        if (ia != null) return ia;
        if (lt == Type.JSONB && o.equals("-") && (rt0 == Type.UNKNOWN || rt.isString()))
            return new Arith((a, b) -> ((Json) conform(a, lt0, Type.JSONB)).removeKey(b instanceof String s ? s : String.valueOf(b)), Type.JSONB);
        if (lt == Type.JSONB && o.equals("-") && rt.intRank >= 0)
            return new Arith((a, b) -> ((Json) conform(a, lt0, Type.JSONB)).removeIndex(((Number) b).longValue()), Type.JSONB);
        if (lt == Type.JSONB && o.equals("-") && rt.elem != null && rt.elem.isString())
            return new Arith((a, b) -> {
                Json j = (Json) conform(a, lt0, Type.JSONB);
                for (Object k : (List<?>) b) if (k != null) j = j.removeKey((String) k);
                return j;
            }, Type.JSONB);
        throw noOperator(lt, o, rt);
    }

    /** timestamp + 'literal' reads the literal as an interval; minus reads it as a timestamp */
    private static Type resolveArith(String o, Type t, Type other) {
        if (!unknown(t)) return t;
        if (t == Type.UNKNOWN && other.isDatetime() && o.equals("+")) return Type.INTERVAL;
        return other;
    }

    static Pattern likeRegex(String pattern, String escape, boolean caseInsensitive) {
        int esc = escape != null && !escape.isEmpty() ? escape.charAt(0) : -1;
        int n = pattern.length();
        StringBuilder sb = new StringBuilder();
        StringBuilder lit = new StringBuilder();
        for (int i = 0; i < n; i++) {
            char c = pattern.charAt(i);
            if (c == esc) {
                if (i + 1 == n) throw SqlErr.of("22025", "LIKE pattern must not end with escape character");
                lit.append(pattern.charAt(++i));
            } else if (c == '%' || c == '_') {
                if (lit.length() > 0) { sb.append(Pattern.quote(lit.toString())); lit.setLength(0); }
                sb.append(c == '%' ? ".*" : ".");
            } else lit.append(c);
        }
        if (lit.length() > 0) sb.append(Pattern.quote(lit.toString()));
        return Pattern.compile(sb.toString(), caseInsensitive ? Pattern.DOTALL | Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE : Pattern.DOTALL);
    }

    /** value as postgres text; char(n) drops its padding */
    static String textOf(Object v, Type t) {
        return t == Type.BPCHAR ? rtrim((String) v) : Values.textForm(v);
    }

    /** sql value as json data, timestamps in iso form */
    static Object jsonScalar(Object v) {
        if (v instanceof Timestamp ts) return Values.timestampText(ts.toLocalDateTime()).replace(' ', 'T');
        if (v instanceof java.sql.Date || v instanceof java.util.UUID) return v.toString();
        if (v instanceof List<?> l) {
            List<Object> out = new ArrayList<>(l.size());
            for (Object x : l) out.add(jsonScalar(x));
            return out;
        }
        if (v instanceof Interval i) return i.text();
        return Json.toData(v);
    }

    /** a sql value as json text, the way the json builders write it */
    static String jsonText(Object v) {
        if (v == null) return "null";
        if (v instanceof Json j) return j.text();
        if (v instanceof List<?> l) {
            StringBuilder sb = new StringBuilder("[");
            for (int i = 0; i < l.size(); i++) { if (i > 0) sb.append(','); sb.append(jsonText(l.get(i))); }
            return sb.append(']').toString();
        }
        return Json.dataText(jsonScalar(v));
    }

    /** whether two types can be compared through index keys */
    static boolean hashable(Type a, Type b) {
        for (Type t : new Type[]{a, b})
            if (unknown(t) || t == Type.BPCHAR || t == Type.FLOAT4 || t == Type.FLOAT8) return false;
        if (!java.util.Objects.equals(a.category, b.category)) return false;
        return !a.isDatetime() || a == b;
    }

    static Object indexKey(Object v) { return Values.indexKey(v); }

    /** index key of the values fs produce for row, null when any is null */
    static Object hashKey(Ex[] fs, Object[] row, Ctx c) {
        if (fs.length == 1) {
            Object v = fs[0].ev(row, c);
            return v == null ? null : Values.indexKey(v);
        }
        List<Object> k = new ArrayList<>(fs.length);
        for (Ex f : fs) {
            Object v = f.ev(row, c);
            if (v == null) return null;
            k.add(Values.indexKey(v));
        }
        return k;
    }

    static List<Object> rowKey(Object[] row) {
        List<Object> k = new ArrayList<>(row.length);
        for (Object v : row) k.add(Values.indexKey(v));
        return k;
    }

    static Object[] concat(Object[] a, Object[] b) {
        Object[] r = new Object[a.length + b.length];
        System.arraycopy(a, 0, r, 0, a.length);
        System.arraycopy(b, 0, r, a.length, b.length);
        return r;
    }

    static Object[] append(Object[] a, Object v) {
        Object[] r = java.util.Arrays.copyOf(a, a.length + 1);
        r[a.length] = v;
        return r;
    }

    static Object[] append(Object[] a, Object[] vs, int from) {
        Object[] r = java.util.Arrays.copyOf(a, a.length + vs.length - from);
        System.arraycopy(vs, from, r, a.length, vs.length - from);
        return r;
    }
}
