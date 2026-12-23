package io.github.sirmspencer.phogres;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.time.LocalDateTime;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/** interval values: months, days and microseconds kept apart, as postgres does */
public final class Interval implements Comparable<Interval> {
    public final long months, days, micros;

    public Interval(long months, long days, long micros) {
        this.months = months; this.days = days; this.micros = micros;
    }

    static final long MICROS_PER_SECOND = 1_000_000L;
    static final long MICROS_PER_DAY = 86_400L * MICROS_PER_SECOND;

    private static final Map<String, long[]> UNITS = new HashMap<>();
    // field: 0 months, 1 days, 2 micros
    private static void unit(int field, long size, String... names) {
        for (String n : names) UNITS.put(n, new long[]{field, size});
    }
    static {
        unit(2, 1, "microsecond", "microseconds", "us", "usec", "usecs");
        unit(2, 1000, "millisecond", "milliseconds", "ms", "msec", "msecs");
        unit(2, MICROS_PER_SECOND, "second", "seconds", "sec", "secs", "s");
        unit(2, 60 * MICROS_PER_SECOND, "minute", "minutes", "min", "mins", "m");
        unit(2, 3600 * MICROS_PER_SECOND, "hour", "hours", "hr", "hrs", "h");
        unit(1, 1, "day", "days", "d");
        unit(1, 7, "week", "weeks", "w");
        unit(0, 1, "month", "months", "mon", "mons");
        unit(0, 12, "year", "years", "yr", "yrs", "y");
        unit(0, 120, "decade", "decades");
        unit(0, 1200, "century", "centuries");
        unit(0, 12000, "millennium", "millennia");
    }

    private static SqlErr invalid(String s) {
        return SqlErr.of("22007", "invalid input syntax for type interval: \"%s\"", s);
    }

    /** accumulator: months, days, micros and fractional days carried from months */
    private static final class Acc {
        long months, days, micros;
        BigDecimal daysFrac = BigDecimal.ZERO;

        void add(BigDecimal n, long[] unit) {
            BigDecimal total = n.multiply(BigDecimal.valueOf(unit[1]));
            BigDecimal whole = total.setScale(0, RoundingMode.DOWN);
            BigDecimal frac = total.subtract(whole);
            switch ((int) unit[0]) {
                case 0 -> { months += whole.longValue(); daysFrac = daysFrac.add(frac.multiply(BigDecimal.valueOf(30))); }
                case 1 -> { days += whole.longValue(); micros += frac.multiply(BigDecimal.valueOf(MICROS_PER_DAY)).setScale(0, RoundingMode.HALF_UP).longValue(); }
                default -> micros += total.setScale(0, RoundingMode.HALF_UP).longValue();
            }
        }

        Interval finish() {
            BigDecimal whole = daysFrac.setScale(0, RoundingMode.DOWN);
            BigDecimal frac = daysFrac.subtract(whole);
            return new Interval(months, days + whole.longValue(),
                micros + frac.multiply(BigDecimal.valueOf(MICROS_PER_DAY)).setScale(0, RoundingMode.HALF_UP).longValue());
        }
    }

    private static final Pattern TIME = Pattern.compile("([+-]?)(\\d+):(\\d+)(?::(\\d+(?:\\.\\d+)?))?");
    private static final Pattern ISO = Pattern.compile("(?i)P(?:(-?[\\d.]+)Y)?(?:(-?[\\d.]+)M)?(?:(-?[\\d.]+)D)?(?:T(?:(-?[\\d.]+)H)?(?:(-?[\\d.]+)M)?(?:(-?[\\d.]+)S)?)?");
    private static final Pattern TOKEN = Pattern.compile("[+-]?\\d+:\\d+(?::\\d+(?:\\.\\d+)?)?|[+-]?\\d+(?:\\.\\d+)?|[+-]?\\.\\d+|[a-z]+");
    private static final Pattern NUMBER = Pattern.compile("[+-]?\\d*(\\.\\d+)?");
    private static final Pattern WORD = Pattern.compile("[a-z]+");

    private static long timeMicros(String s) {
        Matcher m = TIME.matcher(s);
        if (!m.matches()) return 0;
        long v = Long.parseLong(m.group(2)) * 3600 * MICROS_PER_SECOND + Long.parseLong(m.group(3)) * 60 * MICROS_PER_SECOND;
        if (m.group(4) != null) v += new BigDecimal(m.group(4)).multiply(BigDecimal.valueOf(MICROS_PER_SECOND)).setScale(0, RoundingMode.HALF_UP).longValue();
        return "-".equals(m.group(1)) ? -v : v;
    }

    public static Interval parse(String s) {
        String text = s.trim().toLowerCase();
        if (text.startsWith("p")) {
            Matcher m = ISO.matcher(text.toUpperCase());
            if (m.matches()) {
                Acc acc = new Acc();
                String[] names = {"year", "month", "day", "hour", "minute", "second"};
                for (int i = 0; i < 6; i++) if (m.group(i + 1) != null) acc.add(new BigDecimal(m.group(i + 1)), UNITS.get(names[i]));
                return acc.finish();
            }
        }
        boolean ago = text.endsWith(" ago");
        if (ago) text = text.substring(0, text.length() - 4);
        List<String> tokens = new ArrayList<>();
        Matcher tm = TOKEN.matcher(text);
        while (tm.find()) tokens.add(tm.group());
        if (tokens.isEmpty() || !text.replaceAll("\\s+", "").equals(String.join("", tokens))) throw invalid(s);
        Acc acc = new Acc();
        for (int i = 0; i < tokens.size(); i++) {
            String t = tokens.get(i);
            if (t.contains(":")) acc.micros += timeMicros(t);
            else if (NUMBER.matcher(t).matches()) {
                String unit = i + 1 < tokens.size() ? tokens.get(i + 1) : null;
                if (unit != null && WORD.matcher(unit).matches()) {
                    long[] u = UNITS.get(unit);
                    if (u == null) throw invalid(s);
                    acc.add(new BigDecimal(t), u);
                    i++;
                } else acc.add(new BigDecimal(t), UNITS.get("second"));
            } else throw invalid(s);
        }
        Interval v = acc.finish();
        return ago ? v.negate() : v;
    }

    private static String secondsText(long micros) {
        long secs = micros / MICROS_PER_SECOND, frac = micros % MICROS_PER_SECOND;
        String s = String.format("%02d", secs);
        if (frac > 0) s += "." + String.format("%06d", frac).replaceAll("0+$", "");
        return s;
    }

    /** postgres style output, e.g. 1 year 2 mons -3 days +04:05:06 */
    public String text() {
        long[][] parts = {{months / 12}, {months % 12}, {days}};
        String[][] names = {{"year", "years"}, {"mon", "mons"}, {"day", "days"}};
        StringBuilder sb = new StringBuilder();
        boolean before = false, zero = true;
        for (int i = 0; i < 3; i++) {
            long n = parts[i][0];
            if (n == 0) continue;
            if (!zero) sb.append(' ');
            sb.append(before && n > 0 ? "+" : "").append(n).append(' ').append(n == 1 ? names[i][0] : names[i][1]);
            before = n < 0;
            zero = false;
        }
        if (zero || micros != 0) {
            long a = Math.abs(micros);
            if (!zero) sb.append(' ');
            sb.append(micros < 0 ? "-" : before ? "+" : "")
              .append(String.format("%02d:%02d:", a / (3600 * MICROS_PER_SECOND), (a % (3600 * MICROS_PER_SECOND)) / (60 * MICROS_PER_SECOND)))
              .append(secondsText(a % (60 * MICROS_PER_SECOND)));
        }
        return sb.toString();
    }

    /** postgres compares intervals as if a month were 30 days */
    public long compareKey() {
        return (months * 30 + days) * MICROS_PER_DAY + micros;
    }

    @Override public int compareTo(Interval o) { return Long.compare(compareKey(), o.compareKey()); }

    public Interval plus(Interval b) {
        return new Interval(Math.addExact(months, b.months), Math.addExact(days, b.days), Math.addExact(micros, b.micros));
    }

    public Interval negate() { return new Interval(-months, -days, -micros); }

    public Interval times(BigDecimal f) {
        Acc acc = new Acc();
        acc.add(BigDecimal.valueOf(months).multiply(f), new long[]{0, 1});
        acc.add(BigDecimal.valueOf(days).multiply(f), new long[]{1, 1});
        acc.add(BigDecimal.valueOf(micros).multiply(f), new long[]{2, 1});
        return acc.finish();
    }

    public LocalDateTime addTo(LocalDateTime t) {
        return t.plusMonths(months).plusDays(days).plus(micros, ChronoUnit.MICROS);
    }

    public static Interval between(LocalDateTime a, LocalDateTime b) {
        long m = ChronoUnit.MICROS.between(b, a);
        return new Interval(0, m / MICROS_PER_DAY, m % MICROS_PER_DAY);
    }

    @Override public boolean equals(Object o) {
        return o instanceof Interval i && i.months == months && i.days == days && i.micros == micros;
    }

    @Override public int hashCode() { return Long.hashCode(months * 31 + days * 17 + micros); }

    @Override public String toString() { return text(); }
}
