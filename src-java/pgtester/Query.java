package pgtester;

import clojure.lang.PersistentVector;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** executes query plans. everything here is static so compiled lambdas never hold a planner */
@SuppressWarnings("unchecked")
final class Query {
    private Query() {}

    static final Object NONE = new Object();
    static final Object SCAN = new Object();

    // sequences

    /** advances a sequence. sequence state is shared by every db value, so rollback keeps it */
    static long nextValue(Sequence sq, Ctx c) {
        long value;
        synchronized (sq.state) {
            SeqState s = sq.state;
            if (!s.called) s.called = true;
            else {
                Long nv;
                try { nv = Math.addExact(s.value, sq.increment); } catch (ArithmeticException e) { nv = null; }
                if (nv != null && sq.min <= nv && nv <= sq.max) s.value = nv;
                else if (sq.cycle) s.value = sq.increment > 0 ? sq.min : sq.max;
                else throw SqlErr.of("2200H", "nextval: reached %s value of sequence \"%s\" (%d)",
                        sq.increment > 0 ? "maximum" : "minimum", sq.name, sq.increment > 0 ? sq.max : sq.min);
            }
            value = s.value;
        }
        if (c.session != null) {
            c.session.currval.put(sq.name, value);
            c.session.lastval = value;
        }
        return value;
    }

    // index access

    /** index key for a lookup value, NONE when nothing can match, SCAN when the index can't answer */
    static Object lookupKey(X x, Type type, Ctx c) {
        Object v = x.f.ev(Ctx.NO_ROW, c);
        if (v == null) return NONE;
        Type vt = x.runtimeType(v);
        if (vt == Type.UNKNOWN) return Values.indexKey(Values.coerce(v, type, null));
        if (!Objects.equals(vt.category, type.category)) return SCAN;
        if (type.isDatetime() && vt != type) return SCAN;
        return Values.indexKey(v);
    }

    /** row positions found through the index, or null when the table must be scanned */
    static int[] indexPositions(Table t, Access a, Ctx c) {
        if (a == null) return null;
        Object k;
        if (a.lookups.length == 1) {
            k = lookupKey(a.lookups[0], a.types[0], c);
            if (k == SCAN) return null;
            if (k == NONE) return new int[0];
        } else {
            List<Object> ks = new ArrayList<>(a.lookups.length);
            boolean none = false;
            for (int i = 0; i < a.lookups.length; i++) {
                Object x = lookupKey(a.lookups[i], a.types[i], c);
                if (x == SCAN) return null;
                if (x == NONE) none = true;
                ks.add(x);
            }
            if (none) return new int[0];
            k = ks;
        }
        Object pos = t.uniques.get(a.unique).index.valAt(k);
        return pos == null ? new int[0] : new int[]{((Number) pos).intValue()};
    }

    /** rows matching pred, read through the index when possible */
    static List<Object[]> candidateRows(Table t, Access a, Ex pred, Ctx c) {
        PersistentVector rows = t.rows;
        int[] positions = indexPositions(t, a, c);
        List<Object[]> out = new ArrayList<>();
        if (positions != null) {
            for (int p : positions) {
                Object[] r = (Object[]) rows.nth(p);
                if (r != null && (pred == null || Boolean.TRUE.equals(pred.ev(r, c)))) out.add(r);
            }
            return out;
        }
        int n = rows.count();
        for (int i = 0; i < n; i++) {
            Object[] r = (Object[]) rows.nth(i);
            if (r != null && (pred == null || Boolean.TRUE.equals(pred.ev(r, c)))) out.add(r);
        }
        return out;
    }

    static int[] matchingPositions(Table t, Access a, Ex pred, Ctx c) {
        PersistentVector rows = t.rows;
        int[] positions = indexPositions(t, a, c);
        int[] out = new int[positions != null ? positions.length : rows.count()];
        int n = 0;
        if (positions != null) {
            for (int p : positions) {
                Object[] r = (Object[]) rows.nth(p);
                if (r != null && (pred == null || Boolean.TRUE.equals(pred.ev(r, c)))) out[n++] = p;
            }
        } else {
            int cnt = rows.count();
            for (int i = 0; i < cnt; i++) {
                Object[] r = (Object[]) rows.nth(i);
                if (r != null && (pred == null || Boolean.TRUE.equals(pred.ev(r, c)))) out[n++] = i;
            }
        }
        return Arrays.copyOf(out, n);
    }

    // FROM

    static List<Object[]> filter(List<Object[]> rows, Ex pred, Ctx c) {
        if (pred == null) return rows;
        List<Object[]> out = new ArrayList<>();
        for (Object[] r : rows) if (r != null && Boolean.TRUE.equals(pred.ev(r, c))) out.add(r);
        return out;
    }

    static List<Object[]> sourceRows(Db db, Source s, Ctx c) {
        switch (s.kind) {
            case "tagged": {
                PersistentVector rows = Planner.findTable(db, s.table).rows;
                List<Object[]> out = new ArrayList<>();
                int n = rows.count();
                for (int i = 0; i < n; i++) {
                    Object[] r = (Object[]) rows.nth(i);
                    if (r == null) continue;
                    Object[] tagged = Ops.append(r, i);
                    if (s.pred == null || Boolean.TRUE.equals(s.pred.ev(tagged, c))) out.add(tagged);
                }
                return out;
            }
            case "table": return candidateRows(Planner.findTable(db, s.table), null, s.pred, c);
            case "subquery": return filter(run(db, s.plan, c), s.pred, c);
            case "cte": return filter(cteRows(db, s.cte, c), s.pred, c);
            case "worktable": return filter(c.worktables.get(s.key), s.pred, c);
            case "catalog": return filter(s.relation.rows().apply(db), s.pred, c);
            default: throw new IllegalStateException(s.kind);
        }
    }

    static Map<Object, List<Integer>> build(List<Object[]> rows, Ex[] fs, Ctx c) {
        Map<Object, List<Integer>> m = new HashMap<>();
        for (int i = 0; i < rows.size(); i++) {
            Object k = Ops.hashKey(fs, rows.get(i), c);
            if (k != null) m.computeIfAbsent(k, x -> new ArrayList<>(2)).add(i);
        }
        return m;
    }

    static List<Object[]> joinRows(List<Object[]> left, List<Object[]> right, Join j, Ctx c) {
        String kind = j.kind;
        Ex on = j.on;
        Object[] blankLeft = new Object[j.leftWidth], blankRight = new Object[j.rightWidth];
        boolean[] matched = "right".equals(kind) || "full".equals(kind) ? new boolean[right.size()] : null;
        boolean hash = j.hashLeft != null;
        List<Object[]> out = new ArrayList<>();
        if (hash && "inner".equals(kind) && left.size() < right.size()) {
            // inner joins build the hash table on the smaller side
            Map<Object, List<Integer>> m = build(left, j.hashLeft, c);
            for (Object[] r : right) {
                Object k = Ops.hashKey(j.hashRight, r, c);
                if (k == null) continue;
                List<Integer> is = m.get(k);
                if (is == null) continue;
                for (int i : is) {
                    Object[] row = Ops.concat(left.get(i), r);
                    if (on == null || Boolean.TRUE.equals(on.ev(row, c))) out.add(row);
                }
            }
            return out;
        }
        Map<Object, List<Integer>> m = hash ? build(right, j.hashRight, c) : null;
        boolean keepLeft = "left".equals(kind) || "full".equals(kind);
        int rn = right.size();
        for (Object[] l : left) {
            boolean found = false;
            if (m != null) {
                Object k = Ops.hashKey(j.hashLeft, l, c);
                List<Integer> is = k == null ? null : m.get(k);
                if (is != null) for (int i : is) {
                    Object[] row = Ops.concat(l, right.get(i));
                    if (on == null || Boolean.TRUE.equals(on.ev(row, c))) {
                        out.add(row);
                        if (matched != null) matched[i] = true;
                        found = true;
                    }
                }
            } else {
                for (int i = 0; i < rn; i++) {
                    Object[] row = Ops.concat(l, right.get(i));
                    if (on == null || Boolean.TRUE.equals(on.ev(row, c))) {
                        out.add(row);
                        if (matched != null) matched[i] = true;
                        found = true;
                    }
                }
            }
            if (!found && keepLeft) out.add(Ops.concat(l, blankRight));
        }
        if (matched != null) for (int i = 0; i < rn; i++) if (!matched[i]) out.add(Ops.concat(blankLeft, right.get(i)));
        return out;
    }

    /** joins each left row to the rows its LATERAL subquery returns for it */
    static List<Object[]> lateralJoin(Db db, List<Object[]> left, Source s, Join j, Ctx c) {
        Object[] blank = new Object[j.rightWidth];
        List<Object[]> out = new ArrayList<>();
        for (Object[] l : left) {
            boolean found = false;
            for (Object[] r : run(db, s.plan, c.withOuter(l))) {
                Object[] row = Ops.concat(l, r);
                // pushed-down conditions read the enclosing query's scope, so use c
                if ((s.pred == null || Boolean.TRUE.equals(s.pred.ev(r, c))) && (j.on == null || Boolean.TRUE.equals(j.on.ev(row, c)))) {
                    out.add(row);
                    found = true;
                }
            }
            if (!found && "left".equals(j.kind)) out.add(Ops.concat(l, blank));
        }
        return out;
    }

    static List<Object[]> fromRows(Db db, FromPlan f, Ctx c) {
        List<Object[]> rows = sourceRows(db, f.sources.get(0), c);
        for (int i = 0; i < f.joins.size(); i++) {
            Source s = f.sources.get(i + 1);
            Join j = f.joins.get(i);
            rows = "lateral".equals(s.kind) ? lateralJoin(db, rows, s, j, c) : joinRows(rows, sourceRows(db, s, c), j, c);
        }
        return rows;
    }

    // select

    /** input rows that pass WHERE, before grouping */
    static List<Object[]> filteredRows(Db db, SelectPlan p, Ctx c) {
        Corr corr = p.corr;
        if (corr == null) return baseRows(db, p, c);
        // the bucket table only depends on this query's own conditions
        Map<Object, List<Object[]>> buckets = c.perExecution(corr.cacheKey, () -> {
            Map<Object, List<Object[]>> m = new HashMap<>();
            for (Object[] r : baseRows(db, p, c)) {
                Object k = Ops.hashKey(corr.inner, r, c);
                if (k != null) m.computeIfAbsent(k, x -> new ArrayList<>(2)).add(r);
            }
            return m;
        });
        Object k = Ops.hashKey(corr.outer, Ctx.NO_ROW, c);
        List<Object[]> found = k == null ? null : buckets.get(k);
        if (found == null) return List.of();
        return filter(found, corr.pred, c);
    }

    static List<Object[]> baseRows(Db db, SelectPlan p, Ctx c) {
        if (p.singleTable != null) return candidateRows(Planner.findTable(db, p.singleTable), p.access, p.pred, c);
        if (!p.from.sources.isEmpty()) return filter(fromRows(db, p.from, c), p.pred, c);
        List<Object[]> one = new ArrayList<>(1);
        one.add(Ctx.NO_ROW);
        return filter(one, p.pred, c);
    }

    /** one row per group: a representative input row followed by the aggregate values */
    static List<Object[]> groupRows(SelectPlan p, Ctx c, List<Object[]> rows) {
        Collection<List<Object[]>> groups;
        if (p.groupXs.length > 0) {
            Map<Object, List<Object[]>> m = new LinkedHashMap<>();
            Ex[] fs = new Ex[p.groupXs.length];
            for (int i = 0; i < fs.length; i++) fs[i] = p.groupXs[i].f;
            for (Object[] r : rows) {
                Object k;
                if (fs.length == 1) k = Values.indexKey(fs[0].ev(r, c));
                else {
                    List<Object> ks = new ArrayList<>(fs.length);
                    for (Ex f : fs) ks.add(Values.indexKey(f.ev(r, c)));
                    k = ks;
                }
                m.computeIfAbsent(k == null ? NULL_KEY : k, x -> new ArrayList<>()).add(r);
            }
            groups = m.values();
        } else groups = List.of(rows);   // aggregates without GROUP BY always produce one row
        List<Object[]> out = new ArrayList<>(groups.size());
        for (List<Object[]> g : groups) {
            Object[] first = g.isEmpty() ? new Object[p.width] : g.get(0);
            Object[] row = Arrays.copyOf(first, first.length + p.aggs.length);
            for (int i = 0; i < p.aggs.length; i++) row[first.length + i] = p.aggs[i].f.ap(g, c);
            out.add(row);
        }
        return out;
    }

    private static final Object NULL_KEY = new Object();

    static int compareKey(OrderKey k, Object x, Object y) {
        if (x == null && y == null) return 0;
        if (x == null) return k.nullsFirst ? -1 : 1;
        if (y == null) return k.nullsFirst ? 1 : -1;
        return k.asc ? k.cmp.compare(x, y) : k.cmp.compare(y, x);
    }

    /** stable sort. each row's keys are computed once, then the rows are sorted by them */
    static List<Object[]> sortRows(OrderKey[] ks, Ctx c, List<Object[]> rows) {
        if (ks.length == 0 || rows.size() < 2) return rows;
        int nk = ks.length;
        Object[][] decorated = new Object[rows.size()][];
        for (int r = 0; r < decorated.length; r++) {
            Object[] row = rows.get(r);
            Object[] a = new Object[nk + 1];
            for (int i = 0; i < nk; i++) a[i] = ks[i].f.ev(row, c);
            a[nk] = row;
            decorated[r] = a;
        }
        Arrays.sort(decorated, (a, b) -> {
            for (int i = 0; i < nk; i++) {
                int k = compareKey(ks[i], a[i], b[i]);
                if (k != 0) return k;
            }
            return 0;
        });
        List<Object[]> out = new ArrayList<>(decorated.length);
        for (Object[] a : decorated) out.add((Object[]) a[nk]);
        return out;
    }

    static Long rowCount(X x, Ctx c, String state, String what) {
        if (x == null) return null;
        Object n = x.f.ev(Ctx.NO_ROW, c);
        if (n == null) return null;
        long v = ((Number) n).longValue();
        if (v < 0) throw SqlErr.of(state, "%s must not be negative", what);
        return v;
    }

    static <T> List<T> page(List<T> rows, Long off, Long lim) {
        int from = off == null ? 0 : (int) Math.min(off, rows.size());
        int to = lim == null ? rows.size() : (int) Math.min(rows.size(), from + lim);
        return from == 0 && to == rows.size() ? rows : rows.subList(from, to);
    }

    static List<Object[]> outputValues(List<Out> outs, List<Object[]> rows, Ctx c) {
        int n = outs.size();
        Ex[] fs = new Ex[n];
        for (int i = 0; i < n; i++) fs[i] = outs.get(i).f;
        List<Object[]> out = new ArrayList<>(rows.size());
        for (Object[] r : rows) {
            Object[] v = new Object[n];
            for (int i = 0; i < n; i++) v[i] = fs[i].ev(r, c);
            out.add(v);
        }
        return out;
    }

    static List<Object[]> distinctRows(List<Object[]> rows) {
        Set<Object> seen = new HashSet<>();
        List<Object[]> out = new ArrayList<>();
        for (Object[] r : rows) if (seen.add(Ops.rowKey(r))) out.add(r);
        return out;
    }

    static List<Object[]> runSelect(Db db, SelectPlan p, Ctx c) {
        Long lim = rowCount(p.limit, c, "2201W", "LIMIT");
        Long off = rowCount(p.offset, c, "2201X", "OFFSET");
        List<Object[]> rows = filteredRows(db, p, c);
        if (p.grouped) rows = groupRows(p, c, rows);
        if (p.having != null) rows = filter(rows, p.having, c);
        if (!p.windows.isEmpty()) rows = applyWindows(p.windows, c, rows);
        rows = sortRows(p.orderKeys, c, rows);
        if (p.distinctOn != null) {
            Set<Object> seen = new HashSet<>();
            List<Object[]> out = new ArrayList<>();
            for (Object[] r : rows) {
                List<Object> k = new ArrayList<>(p.distinctOn.length);
                for (Ex f : p.distinctOn) k.add(Values.indexKey(f.ev(r, c)));
                if (seen.add(k)) out.add(r);
            }
            rows = out;
        }
        // distinct compares output values; sorting first keeps the requested order
        if (p.distinct) return page(distinctRows(outputValues(p.outs, rows, c)), off, lim);
        return outputValues(p.outs, page(rows, off, lim), c);
    }

    // windows

    static boolean sameKeys(OrderKey[] keys, Ctx c, Object[] a, Object[] b) {
        for (OrderKey k : keys) {
            Object x = k.f.ev(a, c), y = k.f.ev(b, c);
            if (x == null || y == null) { if (!(x == null && y == null)) return false; }
            else if (k.cmp.compare(x, y) != 0) return false;
        }
        return true;
    }

    static BigDecimal numeric(Object v) { return Planner.toNumeric(v); }

    /** values of one window function for a sorted partition */
    static Object[] windowValues(WindowFn w, List<Object[]> part, Ctx c) {
        int n = part.size();
        int[] peerOf = new int[n];
        List<Integer> groupStarts = new ArrayList<>();
        for (int i = 0; i < n; i++) {
            if (i == 0 || !sameKeys(w.orderKeys, c, part.get(i), part.get(i - 1))) groupStarts.add(i);
            peerOf[i] = groupStarts.size() - 1;
        }
        int ngroups = groupStarts.size();
        java.util.function.IntUnaryOperator groupStart = g -> groupStarts.get(g);
        java.util.function.IntUnaryOperator groupEnd = g -> g + 1 < ngroups ? groupStarts.get(g + 1) - 1 : n - 1;
        java.util.function.IntUnaryOperator peerStart = i -> groupStart.applyAsInt(peerOf[i]);
        java.util.function.IntUnaryOperator peerEnd = i -> groupEnd.applyAsInt(peerOf[i]);
        Ex[] args = w.argFs;
        Object[] out = new Object[n];
        switch (w.kind) {
            case "row_number": for (int i = 0; i < n; i++) out[i] = (long) (i + 1); return out;
            case "rank": for (int i = 0; i < n; i++) out[i] = (long) (peerStart.applyAsInt(i) + 1); return out;
            case "dense_rank": for (int i = 0; i < n; i++) out[i] = (long) (peerOf[i] + 1); return out;
            case "percent_rank": for (int i = 0; i < n; i++) out[i] = n == 1 ? 0.0 : (double) peerStart.applyAsInt(i) / (n - 1); return out;
            case "cume_dist": for (int i = 0; i < n; i++) out[i] = (double) (peerEnd.applyAsInt(i) + 1) / n; return out;
            case "ntile":
                for (int i = 0; i < n; i++) {
                    Object k0 = args[0].ev(part.get(i), c);
                    if (k0 == null) continue;
                    long k = ((Number) k0).longValue();
                    if (k <= 0) throw SqlErr.of("22014", "argument of ntile must be greater than zero");
                    k = Math.min(k, n);
                    long size = n / k, extra = n % k, big = extra * (size + 1);
                    out[i] = (int) (i < big ? 1 + i / (size + 1) : extra + 1 + (i - big) / size);
                }
                return out;
            case "lag": case "lead":
                for (int i = 0; i < n; i++) {
                    Object[] r = part.get(i);
                    Object off = args.length > 1 ? args[1].ev(r, c) : (Object) 1L;
                    if (off == null) continue;
                    long o = ((Number) off).longValue();
                    long j = w.kind.equals("lag") ? i - o : i + o;
                    if (j > -1 && j < n) out[i] = args[0].ev(part.get((int) j), c);
                    else if (args.length > 2) out[i] = args[2].ev(r, c);
                }
                return out;
            default:
        }
        Frames fr = new Frames(w, part, c, peerOf, groupStarts);
        switch (w.kind) {
            case "first_value": case "last_value": case "nth_value":
                for (int i = 0; i < n; i++) {
                    int[] se = fr.frameOf(i);
                    int s = se[0], e = se[1];
                    if (s > e) continue;
                    if (w.kind.equals("first_value")) out[i] = args[0].ev(part.get(s), c);
                    else if (w.kind.equals("last_value")) out[i] = args[0].ev(part.get(e), c);
                    else {
                        Object k0 = args[1].ev(part.get(i), c);
                        if (k0 == null) continue;
                        long k = ((Number) k0).longValue();
                        if (k <= 0) throw SqlErr.of("22016", "argument of nth_value must be greater than zero");
                        if (s + k - 1 <= e) out[i] = args[0].ev(part.get((int) (s + k - 1)), c);
                    }
                }
                return out;
            default:
        }
        // aggregates over the frame; consecutive rows with the same frame share a result
        Agg agg = w.agg;
        if (agg.running() && "unbounded-preceding".equals(w.frame.start.kind)) {
            // frames that start at the partition's first row only grow, so one running state serves every row
            Object state = agg.init;
            int upto = -1;
            for (int i = 0; i < n; i++) {
                int e = fr.frameOf(i)[1];
                while (upto < e) { state = agg.step.ap(state, part.get(upto + 1), c); upto++; }
                out[i] = e < 0 ? agg.done.ap(agg.init) : agg.done.ap(state);
            }
            return out;
        }
        int ps = -2, pe = -2;
        Object pv = null;
        for (int i = 0; i < n; i++) {
            int[] se = fr.frameOf(i);
            if (se[0] != ps || se[1] != pe) {
                ps = se[0]; pe = se[1];
                pv = agg.f.ap(ps > pe ? List.of() : part.subList(ps, pe + 1), c);
            }
            out[i] = pv;
        }
        return out;
    }

    /** inclusive frame bounds of each row within a sorted partition */
    static final class Frames {
        final WindowFn w;
        final List<Object[]> part;
        final Ctx c;
        final int[] peerOf;
        final List<Integer> groupStarts;
        final int n, ngroups;

        Frames(WindowFn w, List<Object[]> part, Ctx c, int[] peerOf, List<Integer> groupStarts) {
            this.w = w; this.part = part; this.c = c; this.peerOf = peerOf; this.groupStarts = groupStarts;
            n = part.size();
            ngroups = groupStarts.size();
        }

        int groupStart(int g) { return groupStarts.get(g); }
        int groupEnd(int g) { return g + 1 < ngroups ? groupStarts.get(g + 1) - 1 : n - 1; }
        int peerStart(int i) { return groupStart(peerOf[i]); }
        int peerEnd(int i) { return groupEnd(peerOf[i]); }

        Object offsetOf(X x, Object[] row) {
            Object v = x.f.ev(row, c);
            if (v == null) throw SqlErr.of("22013", "frame starting offset must not be null");
            if (Values.compare(v, 0L) < 0) throw SqlErr.of("22013", "frame starting offset must not be negative");
            return v;
        }

        int pos(Bound b, boolean start, int i) {
            String mode = w.frame.mode;
            switch (b.kind) {
                case "unbounded-preceding": return 0;
                case "unbounded-following": return n - 1;
                case "current": return mode.equals("rows") ? i : start ? peerStart(i) : peerEnd(i);
                default:
            }
            boolean preceding = b.kind.equals("preceding");
            Object[] row = part.get(i);
            switch (mode) {
                case "rows": {
                    long k = ((Number) offsetOf(b.offset, row)).longValue();
                    return (int) Math.max(Integer.MIN_VALUE / 2, Math.min(Integer.MAX_VALUE / 2, preceding ? i - k : i + k));
                }
                case "groups": {
                    long k = ((Number) offsetOf(b.offset, row)).longValue();
                    long g = preceding ? peerOf[i] - k : peerOf[i] + k;
                    if (start) return g < 0 ? 0 : g >= ngroups ? n : groupStart((int) g);
                    return g < 0 ? -1 : g >= ngroups ? n - 1 : groupEnd((int) g);
                }
                default: {
                    // RANGE offsets compare the single order key against the current value
                    OrderKey ok = w.orderKeys[0];
                    Object v = ok.f.ev(row, c);
                    Object k = offsetOf(b.offset, row);
                    if (v == null) return start ? peerStart(i) : peerEnd(i);
                    boolean asc = ok.asc;
                    int sign = preceding ? -1 : 1;
                    if (!asc) sign = -sign;
                    BigDecimal target = sign < 0 ? numeric(v).subtract(numeric(k)) : numeric(v).add(numeric(k));
                    if (start) {
                        for (int j = 0; j < n; j++) {
                            Object x = ok.f.ev(part.get(j), c);
                            if (x == null) continue;
                            int cmp = numeric(x).compareTo(target);
                            if (asc ? cmp >= 0 : cmp <= 0) return j;
                        }
                        return n;
                    }
                    for (int j = n - 1; j >= 0; j--) {
                        Object x = ok.f.ev(part.get(j), c);
                        if (x == null) continue;
                        int cmp = numeric(x).compareTo(target);
                        if (asc ? cmp <= 0 : cmp >= 0) return j;
                    }
                    return -1;
                }
            }
        }

        int[] frameOf(int i) {
            return new int[]{Math.max(0, pos(w.frame.start, true, i)), Math.min(n - 1, pos(w.frame.end, false, i))};
        }
    }

    /** appends each window function's value to every row. rows end up in the last window's order */
    static List<Object[]> applyWindows(List<WindowFn> windows, Ctx c, List<Object[]> rows) {
        for (WindowFn w : windows) {
            OrderKey[] keys = new OrderKey[w.partitionKeys.length + w.orderKeys.length];
            System.arraycopy(w.partitionKeys, 0, keys, 0, w.partitionKeys.length);
            System.arraycopy(w.orderKeys, 0, keys, w.partitionKeys.length, w.orderKeys.length);
            List<Object[]> sorted = sortRows(keys, c, rows);
            int n = sorted.size();
            List<Object[]> out = new ArrayList<>(n);
            int start = 0;
            while (start < n) {
                Object[] first = sorted.get(start);
                int end = start + 1;
                while (end < n && sameKeys(w.partitionKeys, c, first, sorted.get(end))) end++;
                List<Object[]> part = sorted.subList(start, end);
                Object[] vs = windowValues(w, part, c);
                for (int i = 0; i < part.size(); i++) out.add(Ops.append(part.get(i), vs[i]));
                start = end;
            }
            rows = out;
        }
        return rows;
    }

    // WITH

    static Object[] conformRow(Object[] row, List<Type> from, List<Type> to) {
        Object[] out = new Object[row.length];
        for (int i = 0; i < row.length; i++) out[i] = Ops.conform(row[i], from.get(i), to.get(i));
        return out;
    }

    static List<Type> outTypes(Plan p) {
        List<Type> ts = new ArrayList<>();
        for (Out o : p.outs) ts.add(o.type);
        return ts;
    }

    static List<Object[]> runRecursive(Db db, Cte cte, Ctx c) {
        List<Type> types = cte.types;
        List<Type> baseTypes = Planner.queryTypes(cte.base), stepTypes = Planner.queryTypes(cte.step);
        List<Object[]> base = new ArrayList<>();
        for (Object[] r : run(db, cte.base, c)) base.add(conformRow(r, baseTypes, types));
        Set<Object> seen = cte.all ? null : new HashSet<>();
        if (!cte.all) base = distinctRows(base);
        if (seen != null) for (Object[] r : base) seen.add(Ops.rowKey(r));
        List<Object[]> acc = new ArrayList<>(base);
        List<Object[]> working = base;
        while (!working.isEmpty()) {
            List<Object[]> found = new ArrayList<>();
            for (Object[] r : run(db, cte.step, c.withWorktable(cte.recursiveKey, working))) found.add(conformRow(r, stepTypes, types));
            if (!cte.all) {
                List<Object[]> fresh = new ArrayList<>();
                for (Object[] r : found) if (seen.add(Ops.rowKey(r))) fresh.add(r);
                found = fresh;
            }
            acc.addAll(found);
            working = found;
        }
        return acc;
    }

    static List<Object[]> cteRows(Db db, Cte cte, Ctx c) {
        if (cte.correlated) return cte.recursive() ? runRecursive(db, cte, c) : run(db, cte.plan, c);
        return c.perExecution(cte.key, () -> cte.recursive() ? runRecursive(db, cte, c) : run(db, cte.plan, c));
    }

    // set operations and VALUES

    /** keeps or drops rows of l by how many matching rows r still has */
    static List<Object[]> multiset(boolean keep, List<Object[]> l, List<Object[]> r) {
        Map<Object, Integer> counts = new HashMap<>();
        for (Object[] row : r) counts.merge(Ops.rowKey(row), 1, Integer::sum);
        List<Object[]> out = new ArrayList<>();
        for (Object[] row : l) {
            Object k = Ops.rowKey(row);
            int n = counts.getOrDefault(k, 0);
            if (n > 0) counts.put(k, n - 1);
            if (keep == (n > 0)) out.add(row);
        }
        return out;
    }

    static List<Object[]> runSet(Db db, SetPlan p, Ctx c) {
        List<Type> types = outTypes(p);
        List<Object[]> l = new ArrayList<>(), r = new ArrayList<>();
        List<Type> lt = outTypes(p.left), rt = outTypes(p.right);
        for (Object[] row : run(db, p.left, c)) l.add(conformRow(row, lt, types));
        for (Object[] row : run(db, p.right, c)) r.add(conformRow(row, rt, types));
        List<Object[]> rows;
        switch (p.setOp) {
            case "union":
                if (p.all) { rows = l; rows.addAll(r); }
                else { List<Object[]> both = new ArrayList<>(l); both.addAll(r); rows = distinctRows(both); }
                break;
            case "intersect":
                if (p.all) rows = multiset(true, l, r);
                else {
                    Set<Object> rs = new HashSet<>();
                    for (Object[] row : r) rs.add(Ops.rowKey(row));
                    List<Object[]> kept = new ArrayList<>();
                    for (Object[] row : l) if (rs.contains(Ops.rowKey(row))) kept.add(row);
                    rows = distinctRows(kept);
                }
                break;
            default:
                if (p.all) rows = multiset(false, l, r);
                else {
                    Set<Object> rs = new HashSet<>();
                    for (Object[] row : r) rs.add(Ops.rowKey(row));
                    List<Object[]> kept = new ArrayList<>();
                    for (Object[] row : l) if (!rs.contains(Ops.rowKey(row))) kept.add(row);
                    rows = distinctRows(kept);
                }
        }
        Long lim = rowCount(p.limit, c, "2201W", "LIMIT");
        Long off = rowCount(p.offset, c, "2201X", "OFFSET");
        return page(sortRows(p.orderKeys, c, rows), off, lim);
    }

    static List<Object[]> runValues(ValuesPlan p, Ctx c) {
        List<Type> types = outTypes(p);
        List<Object[]> out = new ArrayList<>(p.values.length);
        for (int i = 0; i < p.values.length; i++) {
            Ex[] fs = p.values[i];
            Object[] row = new Object[fs.length];
            for (int j = 0; j < fs.length; j++) row[j] = Ops.conform(fs[j].ev(Ctx.NO_ROW, c), p.rowTypes[i][j], types.get(j));
            out.add(row);
        }
        return out;
    }

    static List<Object[]> run(Db db, Plan p, Ctx c) {
        if (p instanceof SelectPlan s) return runSelect(db, s, c);
        if (p instanceof SetPlan s) return runSet(db, s, c);
        if (p instanceof SrfPlan s) return runSrf(s, c);
        return runValues((ValuesPlan) p, c);
    }

    static List<Object[]> runSrf(SrfPlan p, Ctx c) {
        List<List<Object>> elems = new ArrayList<>();
        int n = 0;
        for (Ex f : p.fs) {
            Object a = f.ev(Ctx.NO_ROW, c);
            List<Object> l = a == null ? List.of() : Values.flatten((List<?>) a);
            elems.add(l);
            n = Math.max(n, l.size());
        }
        int width = p.fs.length + (p.ordinality ? 1 : 0);
        List<Object[]> out = new ArrayList<>(n);
        for (int i = 0; i < n; i++) {
            Object[] row = new Object[width];
            for (int j = 0; j < p.fs.length; j++) { List<Object> l = elems.get(j); row[j] = i < l.size() ? l.get(i) : null; }
            if (p.ordinality) row[p.fs.length] = (long) (i + 1);
            out.add(row);
        }
        return out;
    }
}
