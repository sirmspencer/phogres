package io.github.sirmspencer.phogres;

import java.math.BigDecimal;
import java.math.MathContext;
import java.math.RoundingMode;
import java.nio.charset.StandardCharsets;
import java.sql.Timestamp;
import java.time.DayOfWeek;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.time.ZoneOffset;
import java.time.format.TextStyle;
import java.time.temporal.ChronoUnit;
import java.time.temporal.IsoFields;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.regex.PatternSyntaxException;

/** scalar functions: string, math and date/time */
final class Functions {
    private Functions() {}

    interface FN { Object ap(Object[] vs); }

    // helpers

    static SqlErr noFunction(String fname, List<X> xs) {
        List<String> ts = new ArrayList<>();
        for (X x : xs) ts.add(Ops.unknown(x.type) ? "unknown" : x.type.pgName);
        return SqlErr.of("42883", "function %s(%s) does not exist", fname, String.join(", ", ts));
    }

    static void arity(String fname, List<X> xs, int... counts) {
        for (int c : counts) if (c == xs.size()) return;
        throw noFunction(fname, xs);
    }

    static Ex[] fns(List<X> xs) {
        Ex[] fs = new Ex[xs.size()];
        for (int i = 0; i < fs.length; i++) fs[i] = xs.get(i).f;
        return fs;
    }

    /** applies f to the evaluated arguments, null when any is null */
    static X strict(List<X> xs, Type t, FN f) {
        Ex[] fs = fns(xs);
        if (fs.length == 0) return new X((r, c) -> f.ap(new Object[0]), t);
        if (fs.length == 1) {
            Ex a = fs[0];
            return new X((r, c) -> { Object x = a.ev(r, c); return x == null ? null : f.ap(new Object[]{x}); }, t);
        }
        return new X((r, c) -> {
            Object[] vs = new Object[fs.length];
            for (int i = 0; i < fs.length; i++) {
                vs[i] = fs[i].ev(r, c);
                if (vs[i] == null) return null;
            }
            return f.ap(vs);
        }, t);
    }

    /** applies f to the evaluated arguments, nulls included */
    static X lenient(List<X> xs, Type t, FN f) {
        Ex[] fs = fns(xs);
        return new X((r, c) -> {
            Object[] vs = new Object[fs.length];
            for (int i = 0; i < fs.length; i++) vs[i] = fs[i].ev(r, c);
            return f.ap(vs);
        }, t);
    }

    static BigDecimal bd(Object v) {
        if (v instanceof BigDecimal d) return d;
        if (v instanceof Double || v instanceof Float) return BigDecimal.valueOf(((Number) v).doubleValue());
        return BigDecimal.valueOf(((Number) v).longValue());
    }

    static long lng(Object v) { return ((Number) v).longValue(); }
    static double dbl(Object v) { return ((Number) v).doubleValue(); }
    static String str(Object v) { return (String) v; }

    static Object intOf(Type t, long v) {
        return t == Type.INT8 ? (Object) v : (Object) (int) v;
    }

    static final MathContext MC = new MathContext(34);

    /** scale postgres gives transcendental numeric results */
    static BigDecimal numericScale(BigDecimal v, BigDecimal... inputs) {
        int s = 16;
        for (BigDecimal i : inputs) s = Math.max(s, i.scale());
        return v.setScale(s, RoundingMode.HALF_UP);
    }

    /** postgres text output of a value of type t */
    static String text(Object v, Type t) {
        if (v == null) return null;
        if (v instanceof Timestamp ts && t == Type.TIMESTAMPTZ) return Values.timestamptzText(ts);
        if (v instanceof Boolean b) return b ? "t" : "f";
        return Values.textForm(v);
    }

    // strings

    static int codePoints(String s) { return s.codePointCount(0, s.length()); }

    /** substring by code point positions, 0-based start, clamped */
    static String cpSub(String s, long start, long end) {
        int n = codePoints(s);
        long st = Math.max(0, Math.min(n, start));
        long en = Math.max(st, Math.min(n, end));
        return s.substring(s.offsetByCodePoints(0, (int) st), s.offsetByCodePoints(0, (int) en));
    }

    static String substring(String s, Object from, Object len) {
        long f = lng(from);
        if (len != null && lng(len) < 0) throw SqlErr.of("22011", "negative substring length not allowed");
        return cpSub(s, f - 1, len != null ? (f - 1) + lng(len) : Long.MAX_VALUE);
    }

    static String trimChars(String s, String chars, String mode) {
        int start = 0, end = s.length();
        if (!mode.equals("trailing")) while (start < end && chars.indexOf(s.charAt(start)) >= 0) start++;
        if (!mode.equals("leading")) while (end > start && chars.indexOf(s.charAt(end - 1)) >= 0) end--;
        return s.substring(start, end);
    }

    static String initcap(String s) {
        StringBuilder sb = new StringBuilder();
        boolean prev = false;
        for (char c : s.toCharArray()) {
            sb.append(prev ? Character.toLowerCase(c) : Character.toUpperCase(c));
            prev = Character.isLetterOrDigit(c);
        }
        return sb.toString();
    }

    static String pad(String s, Object n0, String fill, boolean left) {
        long n = lng(n0);
        int len = codePoints(s);
        if (n <= 0) return "";
        if (len >= n) return cpSub(s, 0, n);
        if (fill.isEmpty()) return s;
        StringBuilder p = new StringBuilder();
        for (int i = 0; i < n - len; i++) p.append(fill.charAt(i % fill.length()));
        return left ? p + s : s + p;
    }

    static String splitPart(String s, String delim, Object n0) {
        long n = lng(n0);
        if (n == 0) throw SqlErr.of("22023", "field position must not be zero");
        String[] parts = delim.isEmpty() ? new String[]{s} : s.split(Pattern.quote(delim), -1);
        long i = n > 0 ? n - 1 : parts.length + n;
        return i >= 0 && i < parts.length ? parts[(int) i] : "";
    }

    /** compiles a postgres regular expression with optional flags */
    static Pattern regex(String pat, String flags) {
        String fl = flags == null ? "" : flags;
        try {
            return Pattern.compile(pat, fl.contains("i") ? Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE : 0);
        } catch (PatternSyntaxException e) {
            throw SqlErr.of("2201B", "invalid regular expression: %s", e.getDescription());
        }
    }

    /** postgres replacement text (\1, &) as java replacement text */
    static String regexReplacement(String rep) {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < rep.length(); i++) {
            char c = rep.charAt(i);
            if (c == '\\' && i + 1 < rep.length()) {
                char d = rep.charAt(++i);
                if (Character.isDigit(d)) sb.append('$').append(d);
                else if (d == '&') sb.append('&');
                else sb.append(Matcher.quoteReplacement(String.valueOf(d)));
            } else if (c == '&') sb.append("$0");
            else sb.append(Matcher.quoteReplacement(String.valueOf(c)));
        }
        return sb.toString();
    }

    static String regexpReplace(Object[] vs) {
        String flags = vs.length > 3 ? (String) vs[3] : null;
        Matcher m = regex(str(vs[1]), flags).matcher(str(vs[0]));
        String r = regexReplacement(str(vs[2]));
        return flags != null && flags.contains("g") ? m.replaceAll(r) : m.replaceFirst(r);
    }

    static List<Object> regexpMatch(Object[] vs) {
        Matcher m = regex(str(vs[1]), vs.length > 2 ? (String) vs[2] : null).matcher(str(vs[0]));
        if (!m.find()) return null;
        List<Object> out = new ArrayList<>();
        if (m.groupCount() == 0) out.add(m.group());
        else for (int i = 1; i <= m.groupCount(); i++) out.add(m.group(i));
        return out;
    }

    /** substring(s from pattern): the first group, or the whole match */
    static String regexSubstring(String s, String pat) {
        Matcher m = regex(pat, null).matcher(s);
        if (!m.find()) return null;
        return m.groupCount() > 0 ? m.group(1) : m.group();
    }

    /** SQL SIMILAR TO pattern as a java regex */
    static Pattern similarPattern(String pat, String esc0) {
        Character esc = esc0 != null && !esc0.isEmpty() ? esc0.charAt(0) : null;
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < pat.length(); i++) {
            char c = pat.charAt(i);
            if (esc != null && c == esc && i + 1 < pat.length()) sb.append(Pattern.quote(String.valueOf(pat.charAt(++i))));
            else if (c == '%') sb.append(".*");
            else if (c == '_') sb.append('.');
            else if (c == '.') sb.append("\\.");
            else if (c == '\\') sb.append("\\\\");
            else sb.append(c);
        }
        return Pattern.compile(sb.toString(), Pattern.DOTALL);
    }

    static String quoteIdent(String s) {
        return s.matches("[a-z_][a-z0-9_$]*") ? s : "\"" + s.replace("\"", "\"\"") + "\"";
    }

    static String quoteLiteral(String s) {
        if (s.contains("\\")) return "E'" + s.replace("\\", "\\\\").replace("'", "''") + "'";
        return "'" + s.replace("'", "''") + "'";
    }

    static String formatText(String fmt, Object[] vs, List<Type> ts) {
        StringBuilder sb = new StringBuilder();
        int a = 0;
        for (int i = 0; i < fmt.length(); i++) {
            char c = fmt.charAt(i);
            if (c == '%' && i + 1 < fmt.length()) {
                char d = fmt.charAt(++i);
                if (d == '%') { sb.append('%'); continue; }
                if (d != 's' && d != 'I' && d != 'L') throw SqlErr.of("22023", "unrecognized format() type specifier \"%s\"", d);
                if (a >= vs.length) throw SqlErr.of("22023", "too few arguments for format()");
                Object v = vs[a];
                Type t = ts.get(a);
                a++;
                if (d == 's') { String x = text(v, t); sb.append(x == null ? "" : x); }
                else if (d == 'I') {
                    if (v == null) throw SqlErr.of("22004", "null values cannot be formatted as an SQL identifier");
                    sb.append(quoteIdent(text(v, t)));
                } else sb.append(v == null ? "NULL" : quoteLiteral(text(v, t)));
            } else sb.append(c);
        }
        return sb.toString();
    }

    static String md5(String s) {
        try {
            byte[] d = java.security.MessageDigest.getInstance("MD5").digest(s.getBytes(StandardCharsets.UTF_8));
            StringBuilder sb = new StringBuilder();
            for (byte b : d) sb.append(String.format("%02x", b & 0xff));
            return sb.toString();
        } catch (java.security.NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }

    // numbers

    static BigDecimal roundNumeric(BigDecimal v, long n, RoundingMode mode) {
        BigDecimal r = v.setScale((int) n, mode);
        return n < 0 ? r.setScale(0) : r;
    }

    interface DblF { double ap(double d); }
    interface BdF { BigDecimal ap(BigDecimal d); }

    /** applies a double function, or a BigDecimal function for numeric input */
    static X floatOrNumeric(List<X> xs, String fname, DblF dbl, BdF bdf) {
        arity(fname, xs, 1);
        Type t = xs.get(0).type == Type.NUMERIC ? Type.NUMERIC : Type.FLOAT8;
        if (t == Type.NUMERIC) return strict(xs, t, vs -> bdf.ap(bd(vs[0])));
        return strict(xs, t, vs -> dbl.ap(dbl(vs[0])));
    }

    static double checkPositiveLog(double v) {
        if (v == 0) throw SqlErr.of("2201E", "cannot take logarithm of zero");
        if (v < 0) throw SqlErr.of("2201E", "cannot take logarithm of a negative number");
        return v;
    }

    static BigDecimal checkPositiveLog(BigDecimal v) {
        checkPositiveLog(v.doubleValue());
        return v;
    }

    static BigDecimal bdLn(BigDecimal v) {
        return numericScale(new BigDecimal(Math.log(v.doubleValue()), MC), v);
    }

    // dates

    /** wall clock time of a stored timestamp or date */
    static LocalDateTime ldt(Object v) {
        if (v instanceof Timestamp ts) return ts.toLocalDateTime();
        if (v instanceof java.sql.Date d) return d.toLocalDate().atStartOfDay();
        throw SqlErr.of("42883", "function does not accept %s", v == null ? "null" : v.getClass());
    }

    static long microsOf(LocalDateTime t) { return t.getNano() / 1000; }

    /** seconds since 1970 as numeric; timestamps without a zone count as utc */
    static BigDecimal epochSeconds(Object v, Type t) {
        long secs, micros;
        if (t == Type.TIMESTAMPTZ) {
            Instant i = ((Timestamp) v).toInstant();
            secs = i.getEpochSecond(); micros = i.getNano() / 1000;
        } else {
            LocalDateTime l = ldt(v);
            secs = l.toEpochSecond(ZoneOffset.UTC); micros = microsOf(l);
        }
        return BigDecimal.valueOf(secs).add(BigDecimal.valueOf(micros, 6));
    }

    static String fieldName(Object f0) {
        String f = String.valueOf(f0).toLowerCase();
        switch (f) {
            case "year": case "years": return "year";
            case "month": case "months": case "mon": case "mons": return "month";
            case "day": case "days": return "day";
            case "hour": case "hours": return "hour";
            case "minute": case "minutes": case "min": case "mins": return "minute";
            case "second": case "seconds": case "sec": case "secs": return "second";
            case "millisecond": case "milliseconds": return "milliseconds";
            case "microsecond": case "microseconds": return "microseconds";
            default: return f;
        }
    }

    static BigDecimal whole(long v) { return BigDecimal.valueOf(v); }

    /** extract(field from timestamp/date) as numeric */
    static BigDecimal extractDatetime(Object field, Object v, Type t) {
        LocalDateTime l = ldt(v);
        boolean date = t == Type.DATE;
        String f = fieldName(field);
        if (date && Set.of("hour", "minute", "second", "milliseconds", "microseconds").contains(f))
            throw SqlErr.of("0A000", "unit \"%s\" not supported for type date", field);
        switch (f) {
            case "year": return whole(l.getYear());
            case "month": return whole(l.getMonthValue());
            case "day": return whole(l.getDayOfMonth());
            case "hour": return whole(l.getHour());
            case "minute": return whole(l.getMinute());
            case "second": return whole(l.getSecond()).add(BigDecimal.valueOf(microsOf(l), 6));
            case "milliseconds": return whole(1000L * l.getSecond()).add(BigDecimal.valueOf(microsOf(l), 3));
            case "microseconds": return whole(1000000L * l.getSecond() + microsOf(l));
            case "dow": return whole(l.getDayOfWeek().getValue() % 7);
            case "isodow": return whole(l.getDayOfWeek().getValue());
            case "doy": return whole(l.getDayOfYear());
            case "week": return whole(l.get(IsoFields.WEEK_OF_WEEK_BASED_YEAR));
            case "isoyear": return whole(l.get(IsoFields.WEEK_BASED_YEAR));
            case "quarter": return whole((l.getMonthValue() - 1) / 3 + 1);
            case "decade": return whole(Math.floorDiv(l.getYear(), 10));
            case "century": { int y = l.getYear(); return whole(y > 0 ? (y + 99) / 100 : -((99 - y) / 100)); }
            case "millennium": { int y = l.getYear(); return whole(y > 0 ? (y + 999) / 1000 : -((999 - y) / 1000)); }
            case "julian": return whole(2440588 + l.toLocalDate().toEpochDay());
            case "epoch": return date ? whole(86400 * l.toLocalDate().toEpochDay()) : epochSeconds(v, t);
            default: throw SqlErr.of("22023", "unit \"%s\" not recognized for type %s", field, t.pgName);
        }
    }

    static BigDecimal extractInterval(Object field, Interval v) {
        long months = v.months, days = v.days, micros = v.micros, usecs = micros % 60000000L;
        switch (fieldName(field)) {
            case "year": return whole(months / 12);
            case "month": return whole(months % 12);
            case "day": return whole(days);
            case "hour": return whole(micros / 3600000000L);
            case "minute": return whole((micros % 3600000000L) / 60000000L);
            case "second": return BigDecimal.valueOf(usecs, 6);
            case "milliseconds": return BigDecimal.valueOf(usecs, 3);
            case "microseconds": return whole(usecs);
            case "quarter": return whole((months % 12) / 3 + 1);
            case "decade": return whole(months / 120);
            case "century": return whole(months / 1200);
            case "millennium": return whole(months / 12000);
            case "epoch":
                return BigDecimal.valueOf((months / 12) * 31557600L).add(BigDecimal.valueOf((months % 12) * 2592000L))
                    .add(BigDecimal.valueOf(days * 86400L).add(BigDecimal.valueOf(micros, 6)));
            default: throw SqlErr.of("22023", "unit \"%s\" not supported for type interval", field);
        }
    }

    static BigDecimal extractValue(Object field, Object v, Type t) {
        return t == Type.INTERVAL ? extractInterval(field, (Interval) v) : extractDatetime(field, v, t);
    }

    static LocalDateTime truncateLdt(Object field, LocalDateTime l) {
        LocalDateTime day = l.truncatedTo(ChronoUnit.DAYS);
        switch (fieldName(field)) {
            case "microseconds": return l;
            case "milliseconds": return l.truncatedTo(ChronoUnit.MILLIS);
            case "second": return l.truncatedTo(ChronoUnit.SECONDS);
            case "minute": return l.truncatedTo(ChronoUnit.MINUTES);
            case "hour": return l.truncatedTo(ChronoUnit.HOURS);
            case "day": return day;
            case "week": return day.minusDays(l.getDayOfWeek().getValue() - 1);
            case "month": return day.withDayOfMonth(1);
            case "quarter": return day.withDayOfMonth(1).withMonth(3 * ((l.getMonthValue() - 1) / 3) + 1);
            case "year": return LocalDateTime.of(l.getYear(), 1, 1, 0, 0);
            case "decade": return LocalDateTime.of((int) (10 * Math.floorDiv(l.getYear(), 10)), 1, 1, 0, 0);
            case "century": return LocalDateTime.of(100 * ((l.getYear() - 1) / 100) + 1, 1, 1, 0, 0);
            case "millennium": return LocalDateTime.of(1000 * ((l.getYear() - 1) / 1000) + 1, 1, 1, 0, 0);
            default: throw SqlErr.of("22023", "unit \"%s\" not recognized for type timestamp without time zone", field);
        }
    }

    static Interval truncateInterval(Object field, Interval v) {
        long m = v.months, d = v.days, u = v.micros;
        switch (fieldName(field)) {
            case "microseconds": return new Interval(m, d, u);
            case "milliseconds": return new Interval(m, d, 1000 * (u / 1000));
            case "second": return new Interval(m, d, 1000000 * (u / 1000000));
            case "minute": return new Interval(m, d, 60000000L * (u / 60000000L));
            case "hour": return new Interval(m, d, 3600000000L * (u / 3600000000L));
            case "day": return new Interval(m, d, 0);
            case "month": return new Interval(m, 0, 0);
            case "quarter": return new Interval(3 * (m / 3), 0, 0);
            case "year": return new Interval(12 * (m / 12), 0, 0);
            case "decade": return new Interval(120 * (m / 120), 0, 0);
            case "century": return new Interval(1200 * (m / 1200), 0, 0);
            case "millennium": return new Interval(12000 * (m / 12000), 0, 0);
            default: throw SqlErr.of("22023", "unit \"%s\" not supported for type interval", field);
        }
    }

    /** symbolic difference in years, months, days and time, as postgres computes it */
    static Interval age(LocalDateTime a0, LocalDateTime b0) {
        boolean negative = a0.isBefore(b0);
        LocalDateTime a = negative ? b0 : a0, b = negative ? a0 : b0;
        long u = microsOf(a) - microsOf(b), s = a.getSecond() - b.getSecond(), mi = a.getMinute() - b.getMinute();
        long h = a.getHour() - b.getHour(), d = a.getDayOfMonth() - b.getDayOfMonth(), mo = a.getMonthValue() - b.getMonthValue();
        long y = a.getYear() - b.getYear();
        if (u < 0) { u += 1000000; s--; }
        if (s < 0) { s += 60; mi--; }
        if (mi < 0) { mi += 60; h--; }
        if (h < 0) { h += 24; d--; }
        // days borrow the length of the earlier month
        if (d < 0) { d += LocalDate.of(b.getYear(), b.getMonthValue(), 1).lengthOfMonth(); mo--; }
        if (mo < 0) { mo += 12; y--; }
        Interval v = new Interval(12 * y + mo, d, h * 3600000000L + mi * 60000000L + s * 1000000L + u);
        return negative ? v.negate() : v;
    }

    static final String[] MONTH_NAMES = new String[12];
    static final String[] DAY_NAMES = new String[7];

    static {
        for (int i = 0; i < 12; i++) MONTH_NAMES[i] = java.time.Month.of(i + 1).getDisplayName(TextStyle.FULL, Locale.ENGLISH);
        int[] order = {7, 1, 2, 3, 4, 5, 6};
        for (int i = 0; i < 7; i++) DAY_NAMES[i] = DayOfWeek.of(order[i]).getDisplayName(TextStyle.FULL, Locale.ENGLISH);
    }

    /** applies the case of a template word such as Month, MONTH or month */
    static String cased(String template, String s) {
        if (template.equals(template.toUpperCase())) return s.toUpperCase();
        if (template.equals(template.toLowerCase())) return s.toLowerCase();
        return s;
    }

    static final String[] DATETIME_TOKENS = {"HH24", "HH12", "HH", "MI", "SS", "MS", "US", "AM", "am", "PM", "pm", "A.M.", "P.M.", "YYYY", "YYY", "YY", "Y,YYY",
        "MONTH", "Month", "month", "MON", "Mon", "mon", "MM", "DAY", "Day", "day", "DY", "Dy", "dy", "DDD", "DD", "D", "IW", "ID", "Q", "TZ", "tz", "OF"};

    /** template tokens: {"lit", text}, {"fm"} or {"tok", code} */
    static List<String[]> formatTokens(String fmt) {
        List<String[]> out = new ArrayList<>();
        int i = 0;
        while (i < fmt.length()) {
            String rest = fmt.substring(i);
            if (rest.startsWith("\"")) {
                int end = fmt.indexOf('"', i + 1);
                if (end < 0) end = fmt.length();
                out.add(new String[]{"lit", fmt.substring(i + 1, end)});
                i = end + 1;
            } else if (rest.startsWith("FM")) {
                out.add(new String[]{"fm"});
                i += 2;
            } else {
                String tok = null;
                for (String t : DATETIME_TOKENS) if (rest.startsWith(t)) { tok = t; break; }
                if (tok != null) { out.add(new String[]{"tok", tok}); i += tok.length(); }
                else { out.add(new String[]{"lit", fmt.substring(i, i + 1)}); i++; }
            }
        }
        return out;
    }

    static String toCharDatetime(Object v, Type t, String fmt) {
        LocalDateTime l = ldt(v);
        int hour12 = l.getHour() % 12 == 0 ? 12 : l.getHour() % 12;
        boolean pm = l.getHour() >= 12;
        StringBuilder sb = new StringBuilder();
        boolean fm = false;
        for (String[] tk : formatTokens(fmt)) {
            if (tk[0].equals("fm")) { fm = true; continue; }
            if (tk[0].equals("lit")) { sb.append(tk[1]); fm = false; continue; }
            String s = tk[1];
            boolean f = fm;
            java.util.function.BiFunction<Long, Integer, String> num = (n, width) -> f ? String.valueOf(n) : String.format("%0" + width + "d", n);
            java.util.function.Function<String, String> word = w -> f ? w : String.format("%-9s", w);
            String out;
            switch (s) {
                case "HH24": out = num.apply((long) l.getHour(), 2); break;
                case "HH12": case "HH": out = num.apply((long) hour12, 2); break;
                case "MI": out = num.apply((long) l.getMinute(), 2); break;
                case "SS": out = num.apply((long) l.getSecond(), 2); break;
                case "MS": out = num.apply(microsOf(l) / 1000, 3); break;
                case "US": out = num.apply(microsOf(l), 6); break;
                case "AM": case "PM": out = pm ? "PM" : "AM"; break;
                case "am": case "pm": out = pm ? "pm" : "am"; break;
                case "A.M.": case "P.M.": out = pm ? "P.M." : "A.M."; break;
                case "YYYY": out = num.apply((long) l.getYear(), 4); break;
                case "Y,YYY": out = String.format("%d,%03d", l.getYear() / 1000, l.getYear() % 1000); break;
                case "YYY": out = num.apply((long) Math.floorMod(l.getYear(), 1000), 3); break;
                case "YY": out = num.apply((long) Math.floorMod(l.getYear(), 100), 2); break;
                case "MONTH": case "Month": case "month": out = cased(s, word.apply(MONTH_NAMES[l.getMonthValue() - 1])); break;
                case "MON": case "Mon": case "mon": out = cased(s, MONTH_NAMES[l.getMonthValue() - 1].substring(0, 3)); break;
                case "MM": out = num.apply((long) l.getMonthValue(), 2); break;
                case "DAY": case "Day": case "day": out = cased(s, word.apply(DAY_NAMES[l.getDayOfWeek().getValue() % 7])); break;
                case "DY": case "Dy": case "dy": out = cased(s, DAY_NAMES[l.getDayOfWeek().getValue() % 7].substring(0, 3)); break;
                case "DDD": out = num.apply((long) l.getDayOfYear(), 3); break;
                case "DD": out = num.apply((long) l.getDayOfMonth(), 2); break;
                case "D": out = String.valueOf(l.getDayOfWeek().getValue() % 7 + 1); break;
                case "ID": out = String.valueOf(l.getDayOfWeek().getValue()); break;
                case "IW": out = num.apply((long) l.get(IsoFields.WEEK_OF_WEEK_BASED_YEAR), 2); break;
                case "Q": out = String.valueOf((l.getMonthValue() - 1) / 3 + 1); break;
                default: // TZ tz OF
                    if (t == Type.TIMESTAMPTZ) {
                        ZoneOffset off = ZoneId.systemDefault().getRules().getOffset(((Timestamp) v).toInstant());
                        out = off.toString().replace("Z", "+00");
                        if (s.equals("tz")) out = out.toLowerCase();
                    } else out = "";
            }
            sb.append(out);
            fm = false;
        }
        return sb.toString();
    }

    private static int countDigitSlots(String s) {
        int n = 0;
        for (char c : s.toCharArray()) if (c == '9' || c == '0') n++;
        return n;
    }

    /** to_char for numbers with the 9, 0, '.', ',' and FM template codes */
    static String toCharNumber(Object v, String fmt0) {
        boolean fm = fmt0.startsWith("FM");
        String fmt = fm ? fmt0.substring(2) : fmt0;
        String[] parts = fmt.split("[.D]", 2);
        String intPart = parts[0], fracPart = parts.length > 1 ? parts[1] : null;
        int fracDigits = fracPart == null ? 0 : countDigitSlots(fracPart);
        BigDecimal n = bd(v).setScale(fracDigits, RoundingMode.HALF_UP);
        boolean neg = n.signum() < 0;
        String[] df = n.abs().toPlainString().split("\\.", 2);
        String digits = df[0], frac = df.length > 1 ? df[1] : null;
        int slots = countDigitSlots(intPart);
        if (digits.length() > Math.max(slots, 1))
            return (fm ? "" : " ") + "#".repeat(slots) + (fracPart != null ? "." + "#".repeat(fracDigits) : "");
        String padded = " ".repeat(slots - digits.length()) + digits;
        int firstZero = intPart.indexOf('0');
        if (firstZero < 0) firstZero = slots;
        int zeroFrom = countDigitSlots(intPart.substring(0, Math.min(firstZero, intPart.length())));
        StringBuilder sb = new StringBuilder();
        int di = 0, i = 0;
        for (char c : intPart.toCharArray()) {
            if (c == '9' || c == '0') {
                char d = di < padded.length() ? padded.charAt(di) : ' ';
                di++;
                sb.append(d == ' ' && i >= zeroFrom ? '0' : d);
                i++;
            } else if (c == ',' || c == 'G') {
                sb.append(di < padded.length() && padded.charAt(di) == ' ' ? " " : ",");
            } else sb.append(c);
        }
        String body = sb + (fracPart != null ? "." + (frac == null ? "" : frac) : "");
        int sp = 0;
        while (sp < body.length() && body.charAt(sp) == ' ') sp++;
        body = body.substring(0, sp) + (neg ? "-" : " ") + body.substring(sp);
        return fm ? body.trim() : body;
    }

    record Parsed(LocalDateTime ldt, String offset) {}

    /** to_timestamp/to_date text parsing for the common template codes */
    static Parsed parseWithTemplate(String s, String fmt) {
        List<String> groups = new ArrayList<>();
        StringBuilder pattern = new StringBuilder();
        for (String[] tk : formatTokens(fmt)) {
            if (tk[0].equals("fm")) continue;
            if (tk[0].equals("lit")) { pattern.append(tk[1].isBlank() ? "\\s*" : Pattern.quote(tk[1])); continue; }
            String tok = tk[1];
            groups.add(tok);
            switch (tok) {
                case "YYYY": pattern.append("(\\d{1,4})"); break;
                case "YY": pattern.append("(\\d{1,2})"); break;
                case "MONTH": case "Month": case "month": pattern.append("([A-Za-z]+)\\s*"); break;
                case "MON": case "Mon": case "mon": pattern.append("([A-Za-z]{3})"); break;
                case "DAY": case "Day": case "day": case "DY": case "Dy": case "dy": pattern.append("([A-Za-z]+)\\s*"); break;
                case "AM": case "PM": case "am": case "pm": pattern.append("([AaPp][Mm])"); break;
                case "MS": pattern.append("(\\d{1,3})"); break;
                case "US": pattern.append("(\\d{1,6})"); break;
                case "TZ": case "tz": case "OF": pattern.append("([+-]\\d{2}(?::?\\d{2})?|Z|UTC)"); break;
                default: pattern.append("(\\d{1,3})");
            }
        }
        Matcher m = Pattern.compile("(?i)\\s*" + pattern + ".*").matcher(s);
        if (!m.matches()) throw SqlErr.of("22007", "invalid value \"%s\" for \"%s\"", s, fmt);
        Map<String, String> vals = new HashMap<>();
        for (int i = 0; i < groups.size(); i++) vals.put(groups.get(i), m.group(i + 1));
        java.util.function.Function<String, Long> num = k -> {
            String x = vals.get(k);
            if (x == null) return null;
            try { return Long.parseLong(x); } catch (NumberFormatException e) { return null; }
        };
        Long month = num.apply("MM");
        if (month == null) {
            String name = null;
            for (String k : List.of("MON", "Mon", "mon", "MONTH", "Month", "month")) if (vals.get(k) != null) { name = vals.get(k); break; }
            if (name != null) {
                String p = name.toLowerCase().substring(0, Math.min(3, name.length()));
                for (int i = 0; i < 12; i++) if (MONTH_NAMES[i].toLowerCase().startsWith(p)) { month = (long) i + 1; break; }
            }
        }
        Long year = num.apply("YYYY");
        if (year == null && num.apply("YY") != null) { long yy = num.apply("YY"); year = yy < 70 ? 2000 + yy : 1900 + yy; }
        if (year == null) year = 1L;
        Long hour = num.apply("HH24");
        if (hour == null) {
            Long h = num.apply("HH12");
            if (h == null) h = num.apply("HH");
            String ampm = null;
            for (String k : List.of("AM", "PM", "am", "pm")) if (vals.get(k) != null) { ampm = vals.get(k).toLowerCase(); break; }
            if (h != null) hour = "pm".equals(ampm) && h < 12 ? h + 12 : "am".equals(ampm) && h == 12 ? 0 : h;
        }
        if (hour == null) hour = 0L;
        Long micros = num.apply("US");
        if (micros == null && vals.get("MS") != null) micros = 1000 * Long.parseLong(vals.get("MS"));
        if (micros == null) micros = 0L;
        Long dd = num.apply("DD"), mi = num.apply("MI"), ss = num.apply("SS");
        LocalDateTime l = LocalDateTime.of(year.intValue(), month == null ? 1 : month.intValue(), dd == null ? 1 : dd.intValue(),
            hour.intValue(), mi == null ? 0 : mi.intValue(), ss == null ? 0 : ss.intValue(), (int) (1000 * micros));
        String off = null;
        for (String k : List.of("TZ", "tz", "OF")) if (vals.get(k) != null) { off = vals.get(k); break; }
        return new Parsed(l, off);
    }

    /** 1-based character position of needle in haystack, 0 when absent */
    static int charPosition(String haystack, String needle) {
        int idx = haystack.indexOf(needle);
        return idx < 0 ? 0 : haystack.codePointCount(0, idx) + 1;
    }

    static ZoneId zone(String z) {
        try {
            switch (z.toUpperCase()) {
                case "UTC": case "GMT": case "Z": return ZoneOffset.UTC;
                default: return ZoneId.of(z);
            }
        } catch (Exception e) {
            throw SqlErr.of("22023", "time zone \"%s\" not recognized", z);
        }
    }

    /** x AT TIME ZONE z: timestamptz to wall time in z, or wall time in z to timestamptz */
    static Timestamp atTimeZone(Object v, Type t, String z) {
        if (t == Type.TIMESTAMPTZ) return Timestamp.valueOf(LocalDateTime.ofInstant(((Timestamp) v).toInstant(), zone(z)));
        return Timestamp.from(ldt(v).atZone(zone(z)).toInstant());
    }

    static Timestamp nowInstant() {
        return Timestamp.from(Instant.now().truncatedTo(ChronoUnit.MICROS));
    }

    // registry

    static final Set<String> TEXT_FIRST = Set.of("length", "char_length", "character_length", "octet_length", "substring", "substr", "strpos",
        "btrim", "ltrim", "rtrim", "initcap", "replace", "translate", "split_part", "left", "right", "lpad", "rpad", "repeat", "reverse",
        "starts_with", "md5", "ascii", "quote_ident", "regexp_replace", "regexp_match", "regexp_like", "regexp_split_to_array", "string_to_array");

    private static List<Object> key(Ex[] fs, Object[] row, Ctx c) {
        List<Object> k = new ArrayList<>(fs.length);
        for (Ex f : fs) k.add(f.ev(row, c));
        return k;
    }

    /** compiles a call to a built-in scalar function, or returns null when fname is not one */
    static X compile(String fname, List<X> xs) {
        List<Type> ts = new ArrayList<>();
        for (X x : xs) ts.add(x.type);
        Type t0 = ts.isEmpty() ? null : ts.get(0);
        // postgres has no implicit cast from other types to text for these
        if (TEXT_FIRST.contains(fname) && t0 != null && !(Ops.unknown(t0) || t0.isString())) throw noFunction(fname, xs);
        switch (fname) {
            // strings
            case "length": case "char_length": case "character_length":
                arity(fname, xs, 1);
                return strict(xs, Type.INT4, vs -> codePoints(t0 == Type.BPCHAR ? Ops.rtrim((String) vs[0]) : Values.textForm(vs[0])));
            case "octet_length":
                arity(fname, xs, 1);
                return strict(xs, Type.INT4, vs -> Values.textForm(vs[0]).getBytes(StandardCharsets.UTF_8).length);
            case "substring": case "substr": {
                if (xs.size() == 2 && fname.equals("substring") && Set.of(Type.UNKNOWN, Type.TEXT, Type.VARCHAR, Type.BPCHAR).contains(ts.get(1)))
                    return strict(xs, Type.TEXT, vs -> regexSubstring(Values.textForm(vs[0]), (String) vs[1]));
                arity(fname, xs, 2, 3);
                Ex[] fs = fns(xs);
                return new X((r, c) -> {
                    Object s0 = fs[0].ev(r, c);
                    String s = s0 == null ? null : Values.textForm(s0);
                    Object from = fs[1].ev(r, c);
                    Object len = fs.length == 3 ? fs[2].ev(r, c) : null;
                    if (s != null && from != null && (fs.length == 2 || len != null)) return substring(s, from, len);
                    return null;
                }, Type.TEXT);
            }
            case "strpos":
                arity(fname, xs, 2);
                return strict(xs, Type.INT4, vs -> charPosition(Values.textForm(vs[0]), Values.textForm(vs[1])));
            case "position":
                arity(fname, xs, 2);
                return strict(xs, Type.INT4, vs -> charPosition(Values.textForm(vs[1]), Values.textForm(vs[0])));
            case "btrim": case "ltrim": case "rtrim": {
                arity(fname, xs, 1, 2);
                String mode = fname.equals("btrim") ? "both" : fname.equals("ltrim") ? "leading" : "trailing";
                if (xs.size() == 1) return strict(xs, Type.TEXT, vs -> trimChars(Values.textForm(vs[0]), " ", mode));
                return strict(xs, Type.TEXT, vs -> trimChars(Values.textForm(vs[0]), (String) vs[1], mode));
            }
            case "initcap":
                arity(fname, xs, 1);
                return strict(xs, Type.TEXT, vs -> initcap(Values.textForm(vs[0])));
            case "concat":
                return lenient(xs, Type.TEXT, vs -> {
                    StringBuilder sb = new StringBuilder();
                    for (int i = 0; i < vs.length; i++) { String x = text(vs[i], ts.get(i)); if (x != null) sb.append(x); }
                    return sb.toString();
                });
            case "concat_ws":
                if (xs.isEmpty()) throw noFunction(fname, xs);
                return lenient(xs, Type.TEXT, vs -> {
                    if (vs[0] == null) return null;
                    List<String> parts = new ArrayList<>();
                    for (int i = 1; i < vs.length; i++) { String x = text(vs[i], ts.get(i)); if (x != null) parts.add(x); }
                    return String.join((String) vs[0], parts);
                });
            case "replace":
                arity(fname, xs, 3);
                return strict(xs, Type.TEXT, vs -> ((String) vs[1]).isEmpty() ? vs[0] : ((String) vs[0]).replace((String) vs[1], (String) vs[2]));
            case "translate":
                arity(fname, xs, 3);
                return strict(xs, Type.TEXT, vs -> {
                    String s = (String) vs[0], from = (String) vs[1], to = (String) vs[2];
                    StringBuilder sb = new StringBuilder();
                    for (char ch : s.toCharArray()) {
                        int i = from.indexOf(ch);
                        if (i < 0) sb.append(ch);
                        else if (i < to.length()) sb.append(to.charAt(i));
                    }
                    return sb.toString();
                });
            case "split_part":
                arity(fname, xs, 3);
                return strict(xs, Type.TEXT, vs -> splitPart((String) vs[0], (String) vs[1], vs[2]));
            case "left": case "right":
                arity(fname, xs, 2);
                return strict(xs, Type.TEXT, vs -> {
                    String s = (String) vs[0];
                    int len = codePoints(s);
                    long n = lng(vs[1]);
                    long k = n < 0 ? Math.max(0, len + n) : Math.min(n, len);
                    return fname.equals("left") ? cpSub(s, 0, k) : cpSub(s, len - k, len);
                });
            case "lpad": case "rpad": {
                arity(fname, xs, 2, 3);
                boolean left = fname.equals("lpad");
                if (xs.size() == 2) return strict(xs, Type.TEXT, vs -> pad((String) vs[0], vs[1], " ", left));
                return strict(xs, Type.TEXT, vs -> pad((String) vs[0], vs[1], (String) vs[2], left));
            }
            case "repeat":
                arity(fname, xs, 2);
                return strict(xs, Type.TEXT, vs -> ((String) vs[0]).repeat((int) Math.max(0, lng(vs[1]))));
            case "reverse":
                arity(fname, xs, 1);
                return strict(xs, Type.TEXT, vs -> new StringBuilder(String.valueOf(vs[0])).reverse().toString());
            case "starts_with":
                arity(fname, xs, 2);
                return strict(xs, Type.BOOL, vs -> ((String) vs[0]).startsWith((String) vs[1]));
            case "md5":
                arity(fname, xs, 1);
                return strict(xs, Type.TEXT, vs -> md5(Values.textForm(vs[0])));
            case "chr":
                arity(fname, xs, 1);
                return strict(xs, Type.TEXT, vs -> {
                    if (lng(vs[0]) <= 0) throw SqlErr.of("54000", "null character not permitted");
                    return new String(Character.toChars((int) lng(vs[0])));
                });
            case "ascii":
                arity(fname, xs, 1);
                return strict(xs, Type.INT4, vs -> ((String) vs[0]).isEmpty() ? 0 : ((String) vs[0]).codePointAt(0));
            case "to_hex":
                arity(fname, xs, 1);
                return strict(xs, Type.TEXT, vs -> Long.toHexString(lng(vs[0])));
            case "quote_ident":
                arity(fname, xs, 1);
                return strict(xs, Type.TEXT, vs -> quoteIdent((String) vs[0]));
            case "quote_literal":
                arity(fname, xs, 1);
                return strict(xs, Type.TEXT, vs -> quoteLiteral(text(vs[0], t0)));
            case "quote_nullable":
                arity(fname, xs, 1);
                return lenient(xs, Type.TEXT, vs -> vs[0] == null ? "NULL" : quoteLiteral(text(vs[0], t0)));
            case "format":
                if (xs.isEmpty()) throw noFunction(fname, xs);
                return lenient(xs, Type.TEXT, vs -> vs[0] == null ? null
                    : formatText((String) vs[0], Arrays.copyOfRange(vs, 1, vs.length), ts.subList(1, ts.size())));
            case "regexp_replace":
                arity(fname, xs, 3, 4);
                return strict(xs, Type.TEXT, Functions::regexpReplace);
            case "regexp_match":
                arity(fname, xs, 2, 3);
                return strict(xs, Type.arrayOf(Type.TEXT), Functions::regexpMatch);
            case "regexp_like":
                arity(fname, xs, 2, 3);
                return strict(xs, Type.BOOL, vs -> regex((String) vs[1], vs.length > 2 ? (String) vs[2] : null).matcher((String) vs[0]).find());
            case "regexp_split_to_array":
                arity(fname, xs, 2, 3);
                return strict(xs, Type.arrayOf(Type.TEXT), vs ->
                    new ArrayList<Object>(Arrays.asList(regex((String) vs[1], vs.length > 2 ? (String) vs[2] : null).split((String) vs[0], -1))));
            case "string_to_array": {
                arity(fname, xs, 2, 3);
                Ex[] fs = fns(xs);
                return new X((r, c) -> {
                    Object s0 = fs[0].ev(r, c);
                    if (s0 == null) return null;
                    String s = (String) s0;
                    Object d = fs[1].ev(r, c);
                    Object nullStr = fs.length == 3 ? fs[2].ev(r, c) : null;
                    List<String> parts;
                    if (s.isEmpty()) parts = List.of();
                    else if (d == null) { parts = new ArrayList<>(); for (char ch : s.toCharArray()) parts.add(String.valueOf(ch)); }
                    else if (((String) d).isEmpty()) parts = List.of(s);
                    else parts = Arrays.asList(s.split(Pattern.quote((String) d), -1));
                    List<Object> out = new ArrayList<>();
                    for (String p : parts) out.add(p.equals(nullStr) ? null : p);
                    return out;
                }, Type.arrayOf(Type.TEXT));
            }

            // numbers
            case "abs":
                arity(fname, xs, 1);
                return strict(xs, Ops.unknown(t0) ? Type.FLOAT8 : t0, vs -> {
                    Object v = vs[0];
                    if (v instanceof BigDecimal d) return d.abs();
                    if (t0.intRank >= 0) return intOf(t0, Math.abs(lng(v)));
                    return Math.abs(dbl(v));
                });
            case "ceil": case "ceiling":
                return floatOrNumeric(xs, fname, Math::ceil, d -> d.setScale(0, RoundingMode.CEILING));
            case "floor":
                return floatOrNumeric(xs, fname, Math::floor, d -> d.setScale(0, RoundingMode.FLOOR));
            case "round": case "trunc": {
                RoundingMode mode = fname.equals("round") ? RoundingMode.HALF_UP : RoundingMode.DOWN;
                arity(fname, xs, 1, 2);
                if (xs.size() == 2) return strict(xs, Type.NUMERIC, vs -> roundNumeric(bd(vs[0]), lng(vs[1]), mode));
                return floatOrNumeric(xs, fname, fname.equals("round") ? Math::rint : d -> d < 0 ? Math.ceil(d) : Math.floor(d),
                    d -> roundNumeric(d, 0, mode));
            }
            case "sign":
                return floatOrNumeric(xs, fname, Math::signum, d -> BigDecimal.valueOf(d.signum()));
            case "sqrt":
                return floatOrNumeric(xs, fname,
                    d -> { if (d < 0) throw SqlErr.of("2201F", "cannot take square root of a negative number"); return Math.sqrt(d); },
                    d -> { if (d.signum() < 0) throw SqlErr.of("2201F", "cannot take square root of a negative number"); return numericScale(d.sqrt(MC), d); });
            case "cbrt":
                arity(fname, xs, 1);
                return strict(xs, Type.FLOAT8, vs -> Math.cbrt(dbl(vs[0])));
            case "exp":
                return floatOrNumeric(xs, fname, Math::exp, d -> numericScale(new BigDecimal(Math.exp(d.doubleValue()), MC), d));
            case "ln":
                return floatOrNumeric(xs, fname, d -> Math.log(checkPositiveLog(d)), d -> bdLn(checkPositiveLog(d)));
            case "log":
                if (xs.size() == 2)
                    return strict(xs, Type.NUMERIC, vs -> {
                        checkPositiveLog(dbl(vs[0]));
                        checkPositiveLog(dbl(vs[1]));
                        return numericScale(new BigDecimal(Math.log(dbl(vs[1])) / Math.log(dbl(vs[0])), MC), bd(vs[0]), bd(vs[1]));
                    });
                return floatOrNumeric(xs, fname, d -> Math.log10(checkPositiveLog(d)),
                    d -> numericScale(new BigDecimal(Math.log10(checkPositiveLog(d).doubleValue()), MC), d));
            case "power": case "pow": case "^":
                arity(fname, xs, 2);
                if (ts.contains(Type.NUMERIC))
                    return strict(xs, Type.NUMERIC, vs -> {
                        BigDecimal a = bd(vs[0]), b = bd(vs[1]);
                        if (b.remainder(BigDecimal.ONE).signum() == 0 && b.abs().compareTo(BigDecimal.valueOf(1000)) < 0) {
                            int n = b.intValue();
                            BigDecimal p = n < 0 ? BigDecimal.ONE.divide(a.pow(-n, MC), MC) : a.pow(n, MC);
                            return numericScale(p, a);
                        }
                        return numericScale(new BigDecimal(Math.pow(a.doubleValue(), b.doubleValue()), MC), a);
                    });
                return strict(xs, Type.FLOAT8, vs -> Math.pow(dbl(vs[0]), dbl(vs[1])));
            case "mod": {
                arity(fname, xs, 2);
                Type t;
                if (ts.contains(Type.NUMERIC) || ts.contains(Type.FLOAT4) || ts.contains(Type.FLOAT8) || ts.contains(Type.UNKNOWN)) t = Type.NUMERIC;
                else if (ts.contains(Type.INT8)) t = Type.INT8;
                else if (ts.contains(Type.INT4)) t = Type.INT4;
                else t = Type.INT2;
                return strict(xs, t, vs -> {
                    if (t == Type.NUMERIC) {
                        if (bd(vs[1]).signum() == 0) throw Ops.divisionByZero();
                        return bd(vs[0]).remainder(bd(vs[1]));
                    }
                    if (lng(vs[1]) == 0) throw Ops.divisionByZero();
                    return intOf(t, lng(vs[0]) % lng(vs[1]));
                });
            }
            case "div":
                arity(fname, xs, 2);
                return strict(xs, Type.NUMERIC, vs -> {
                    if (bd(vs[1]).signum() == 0) throw Ops.divisionByZero();
                    return bd(vs[0]).divideToIntegralValue(bd(vs[1])).setScale(0, RoundingMode.DOWN);
                });
            case "gcd": case "lcm": {
                arity(fname, xs, 2);
                Type t = ts.contains(Type.INT8) ? Type.INT8 : Type.INT4;
                return strict(xs, t, vs -> {
                    long a = lng(vs[0]), b = lng(vs[1]);
                    long g = java.math.BigInteger.valueOf(a).gcd(java.math.BigInteger.valueOf(b)).longValue();
                    if (fname.equals("gcd")) return intOf(t, g);
                    return intOf(t, a == 0 || b == 0 ? 0 : Math.abs((a * b) / g));
                });
            }
            case "pi":
                arity(fname, xs, 0);
                return strict(xs, Type.FLOAT8, vs -> Math.PI);
            case "random":
                arity(fname, xs, 0);
                return new X((r, c) -> Math.random(), Type.FLOAT8);
            case "degrees": case "radians": case "sin": case "cos": case "tan": case "asin": case "acos": case "atan": case "cot": {
                arity(fname, xs, 1);
                DblF f = switch (fname) {
                    case "degrees" -> Math::toDegrees;
                    case "radians" -> Math::toRadians;
                    case "sin" -> Math::sin;
                    case "cos" -> Math::cos;
                    case "tan" -> Math::tan;
                    case "asin" -> Math::asin;
                    case "acos" -> Math::acos;
                    case "atan" -> Math::atan;
                    default -> d -> 1.0 / Math.tan(d);
                };
                return strict(xs, Type.FLOAT8, vs -> f.ap(dbl(vs[0])));
            }
            case "atan2":
                arity(fname, xs, 2);
                return strict(xs, Type.FLOAT8, vs -> Math.atan2(dbl(vs[0]), dbl(vs[1])));
            case "width_bucket":
                arity(fname, xs, 4);
                return strict(xs, Type.INT4, vs -> {
                    double x = dbl(vs[0]), lo = dbl(vs[1]), hi = dbl(vs[2]);
                    long n = lng(vs[3]);
                    if (n <= 0) throw SqlErr.of("2201G", "count must be greater than zero");
                    if (x < lo) return 0;
                    if (x >= hi) return (int) (n + 1);
                    return (int) (1 + (long) Math.floor((x - lo) * n / (hi - lo)));
                });
            case "scale":
                arity(fname, xs, 1);
                return strict(xs, Type.INT4, vs -> Math.max(0, bd(vs[0]).scale()));
            case "trim_scale":
                arity(fname, xs, 1);
                return strict(xs, Type.NUMERIC, vs -> {
                    BigDecimal s = bd(vs[0]).stripTrailingZeros();
                    return s.scale() < 0 ? s.setScale(0) : s;
                });

            // date and time
            case "extract": case "date_part": {
                arity(fname, xs, 2);
                Type vt = ts.get(1);
                if (fname.equals("extract")) return strict(xs, Type.NUMERIC, vs -> extractValue(vs[0], vs[1], vt));
                return strict(xs, Type.FLOAT8, vs -> extractValue(vs[0], vs[1], vt).doubleValue());
            }
            case "date_trunc": {
                arity(fname, xs, 2);
                Type vt = ts.get(1);
                Type rt = vt == Type.TIMESTAMP || vt == Type.INTERVAL ? vt : Type.TIMESTAMPTZ;
                return strict(xs, rt, vs -> vt == Type.INTERVAL
                    ? truncateInterval(vs[0], (Interval) vs[1])
                    : Timestamp.valueOf(truncateLdt(vs[0], ldt(vs[1]))));
            }
            case "age":
                arity(fname, xs, 1, 2);
                if (xs.size() == 1) {
                    Ex f = xs.get(0).f;
                    return new X((r, c) -> {
                        Object v = f.ev(r, c);
                        return v == null ? null : age(ldt(c.now).toLocalDate().atStartOfDay(), ldt(v));
                    }, Type.INTERVAL);
                }
                return strict(xs, Type.INTERVAL, vs -> age(ldt(vs[0]), ldt(vs[1])));
            case "make_date":
                arity(fname, xs, 3);
                return strict(xs, Type.DATE, vs -> {
                    try {
                        return java.sql.Date.valueOf(LocalDate.of((int) lng(vs[0]), (int) lng(vs[1]), (int) lng(vs[2])));
                    } catch (java.time.DateTimeException e) {
                        throw SqlErr.of("22008", "date field value out of range: %d-%02d-%02d", lng(vs[0]), lng(vs[1]), lng(vs[2]));
                    }
                });
            case "make_timestamp":
                arity(fname, xs, 6);
                return strict(xs, Type.TIMESTAMP, vs -> {
                    long micros = Math.round(1e6 * dbl(vs[5]));
                    return Timestamp.valueOf(LocalDateTime.of((int) lng(vs[0]), (int) lng(vs[1]), (int) lng(vs[2]), (int) lng(vs[3]), (int) lng(vs[4]))
                        .plus(micros, ChronoUnit.MICROS));
                });
            case "make_interval":
                if (xs.size() > 7) throw noFunction(fname, xs);
                return strict(xs, Type.INTERVAL, vs -> {
                    long[] a = new long[6];
                    for (int i = 0; i < Math.min(6, vs.length); i++) a[i] = lng(vs[i]);
                    double s = vs.length > 6 ? dbl(vs[6]) : 0;
                    return new Interval(12 * a[0] + a[1], 7 * a[2] + a[3], 3600000000L * a[4] + 60000000L * a[5] + Math.round(1e6 * s));
                });
            case "to_timestamp":
                arity(fname, xs, 1, 2);
                if (xs.size() == 1) return strict(xs, Type.TIMESTAMPTZ, vs -> Timestamp.from(Instant.ofEpochSecond(0, Math.round(1e9 * dbl(vs[0])))));
                return strict(xs, Type.TIMESTAMPTZ, vs -> {
                    Parsed p = parseWithTemplate((String) vs[0], (String) vs[1]);
                    if (p.offset() != null) {
                        String off = p.offset().toUpperCase();
                        String zo = off.equals("Z") || off.equals("UTC") ? "Z" : p.offset();
                        return Timestamp.from(p.ldt().atOffset(ZoneOffset.of(zo)).toInstant());
                    }
                    return Timestamp.valueOf(p.ldt());
                });
            case "to_date":
                arity(fname, xs, 2);
                return strict(xs, Type.DATE, vs -> java.sql.Date.valueOf(parseWithTemplate((String) vs[0], (String) vs[1]).ldt().toLocalDate()));
            case "to_char":
                arity(fname, xs, 2);
                if (t0.isDatetime()) return strict(xs, Type.TEXT, vs -> toCharDatetime(vs[0], t0, (String) vs[1]));
                if (t0.isNumeric()) return strict(xs, Type.TEXT, vs -> toCharNumber(vs[0], (String) vs[1]));
                return strict(xs, Type.TEXT, vs -> { throw SqlErr.unsupported("to_char for %s", t0.pgName); });
            case "clock_timestamp": case "statement_timestamp":
                arity(fname, xs, 0);
                return new X((r, c) -> nowInstant(), Type.TIMESTAMPTZ);
            case "transaction_timestamp":
                arity(fname, xs, 0);
                return new X((r, c) -> c.now, Type.TIMESTAMPTZ);
            case "localtimestamp":
                arity(fname, xs, 0);
                return new X((r, c) -> Timestamp.valueOf(ldt(c.now)), Type.TIMESTAMP);
            case "timezone": {
                arity(fname, xs, 2);
                Type vt = ts.get(1);
                return strict(xs, vt == Type.TIMESTAMPTZ ? Type.TIMESTAMP : Type.TIMESTAMPTZ, vs -> atTimeZone(vs[1], vt, (String) vs[0]));
            }

            // other
            case "num_nulls": case "num_nonnulls": {
                boolean nulls = fname.equals("num_nulls");
                return lenient(xs, Type.INT4, vs -> {
                    int n = 0;
                    for (Object v : vs) if ((v == null) == nulls) n++;
                    return n;
                });
            }
            case "to_tsvector": case "to_tsquery": case "plainto_tsquery": case "phraseto_tsquery": case "websearch_to_tsquery": {
                arity(fname, xs, 1, 2);
                // without a configuration postgres uses default_text_search_config, english
                List<X> args = xs.size() == 2 ? xs : List.of(new X((r, c) -> "english", Type.TEXT), xs.get(0));
                return strict(args, fname.equals("to_tsvector") ? Type.TSVECTOR : Type.TSQUERY, vs -> {
                    String text = Values.textForm(vs[1]);
                    return switch (fname) {
                        case "to_tsvector" -> TextSearch.toTsvector(vs[0], text);
                        case "to_tsquery" -> TextSearch.toTsquery(vs[0], text);
                        case "plainto_tsquery" -> TextSearch.plaintoTsquery(vs[0], text);
                        case "phraseto_tsquery" -> TextSearch.phrasetoTsquery(vs[0], text);
                        default -> TextSearch.websearchToTsquery(vs[0], text);
                    };
                });
            }
            case "@@": {
                Type lt = ts.get(0), rt = ts.get(1);
                boolean flip;
                if (lt == Type.TSVECTOR && (rt == Type.TSQUERY || rt == Type.UNKNOWN)) flip = false;
                else if (lt == Type.TSQUERY && (rt == Type.TSVECTOR || rt == Type.UNKNOWN)) flip = true;
                else if (lt == Type.UNKNOWN && rt == Type.TSQUERY) flip = false;
                else throw noFunction(fname, xs);
                return strict(xs, Type.BOOL, vs -> flip
                    ? TextSearch.match((TextSearch.TsVector) Values.coerce(vs[1], Type.TSVECTOR, null), (TextSearch.TsQuery) vs[0])
                    : TextSearch.match((TextSearch.TsVector) Values.coerce(vs[0], Type.TSVECTOR, null), (TextSearch.TsQuery) Values.coerce(vs[1], Type.TSQUERY, null)));
            }
            case "pg_typeof": {
                arity(fname, xs, 1);
                String name = Ops.unknown(t0) ? "unknown" : t0.displayName();
                return new X((r, c) -> name, Type.TEXT);
            }
            case "uuid_generate_v4":
                arity(fname, xs, 0);
                return new X((r, c) -> java.util.UUID.randomUUID(), Type.UUID);
            case "current_user": case "session_user": case "user":
                return new X((r, c) -> "postgres", Type.TEXT);
            case "current_schema":
                arity(fname, xs, 0);
                return new X((r, c) -> { List<String> ps = Names.pathSchemas(c.db); return ps.isEmpty() ? null : ps.get(0); }, Type.TEXT);
            case "current_schemas": {
                arity(fname, xs, 1);
                Ex f = xs.get(0).f;
                return new X((r, c) -> {
                    Object implicit = f.ev(r, c);
                    if (implicit == null) return null;
                    List<String> out = new ArrayList<>();
                    if (Boolean.TRUE.equals(implicit)) out.add("pg_catalog");
                    out.addAll(Names.pathSchemas(c.db));
                    return out;
                }, Type.arrayOf(Type.TEXT));
            }
            case "current_database": case "current_catalog":
                arity(fname, xs, 0);
                return new X((r, c) -> "pg_tester", Type.TEXT);
            case "version":
                arity(fname, xs, 0);
                return new X((r, c) -> "PostgreSQL 17.0 (pg-tester)", Type.TEXT);
            case "pg_backend_pid":
                arity(fname, xs, 0);
                return new X((r, c) -> 1, Type.INT4);
            case "to_regclass": {
                arity(fname, xs, 1);
                Ex f = xs.get(0).f;
                return new X((r, c) -> {
                    String n = Values.regclassName(f.ev(r, c));
                    if (n == null) return null;
                    Db db = c.db;
                    String k = Names.lookup(db, n, x -> db.table(x) != null ? db.table(x) : db.view(x) != null ? db.view(x)
                        : db.sequence(x) != null ? db.sequence(x) : db.index(x));
                    return k == null ? null : Names.display(k);
                }, Type.TEXT);
            }
            // advisory locks: one connection's view, held counts kept in the session
            case "pg_advisory_lock": case "pg_advisory_xact_lock": {
                Ex[] fs = fns(xs);
                return new X((r, c) -> {
                    if (fname.equals("pg_advisory_lock") && c.session != null) c.session.advisory.merge(key(fs, r, c), 1, Integer::sum);
                    return null;
                }, Type.TEXT);
            }
            case "pg_try_advisory_lock": case "pg_try_advisory_xact_lock": {
                Ex[] fs = fns(xs);
                return new X((r, c) -> {
                    if (fname.equals("pg_try_advisory_lock") && c.session != null) c.session.advisory.merge(key(fs, r, c), 1, Integer::sum);
                    return true;
                }, Type.BOOL);
            }
            case "pg_advisory_unlock": {
                Ex[] fs = fns(xs);
                return new X((r, c) -> {
                    if (c.session == null) return false;
                    List<Object> k = key(fs, r, c);
                    int held = c.session.advisory.getOrDefault(k, 0);
                    if (held > 0) c.session.advisory.put(k, held - 1);
                    return held > 0;
                }, Type.BOOL);
            }
            case "pg_advisory_unlock_all":
                return new X((r, c) -> { if (c.session != null) c.session.advisory.clear(); return null; }, Type.TEXT);
            default:
                return null;
        }
    }
}
