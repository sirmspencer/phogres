package io.github.sirmspencer.phogres;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** a compiled expression: reads a row in a context */
@FunctionalInterface
interface Ex {
    Object ev(Object[] row, Ctx c);
}

/** a compiled expression and its static type. column is set for plain column references */
final class X {
    final Ex f;
    final Type type;
    final Entry column;

    X(Ex f, Type type) { this(f, type, null); }
    X(Ex f, Type type, Entry column) { this.f = f; this.type = type; this.column = column; }

    static X constant(Object v, Type t) { return new X((r, c) -> v, t); }

    Type runtimeType(Object v) { return type == Type.DYNAMIC ? Values.valueType(v) : type; }
}

/** a column visible to expressions; idx is its position in the row */
final class Entry {
    String source;
    String table;
    String name;
    Type type;
    int idx = -1;
    int[] idxs;         // merged JOIN USING columns read several positions
    boolean merged;
    Pick pick;
    int[] pk;

    interface Pick { Object get(Object[] row); }

    static Entry of(String source, String table, String name, Type type, int idx) {
        Entry e = new Entry();
        e.source = source; e.table = table; e.name = name; e.type = type; e.idx = idx;
        return e;
    }

    Entry copy() {
        Entry e = new Entry();
        e.source = source; e.table = table; e.name = name; e.type = type; e.idx = idx; e.idxs = idxs;
        e.merged = merged; e.pick = pick; e.pk = pk;
        return e;
    }

    int[] positions() { return idxs != null ? idxs : new int[]{idx}; }

    Ex reader() {
        if (pick != null) { Pick p = pick; return (row, c) -> p.get(row); }
        int i = idx;
        return (row, c) -> row[i];
    }
}

/** rows of enclosing queries, innermost first */
final class Outer {
    final Object[] row;
    final Outer next;

    Outer(Object[] row, Outer next) { this.row = row; this.next = next; }

    Object[] nth(int depth) {
        Outer o = this;
        for (int i = 0; i < depth; i++) o = o.next;
        return o.row;
    }
}

/** per-connection state that survives statements: currval, lastval, advisory locks */
final class Session {
    /** search_path set by SET, and by SET LOCAL until the transaction ends */
    List<String> path, localPath;
    /** the session path before the transaction's first SET, restored on rollback */
    boolean txSaved;
    List<String> txPath;

    List<String> effectivePath() { return localPath != null ? localPath : path != null ? path : Names.DEFAULT_PATH; }

    final Map<String, Long> currval = new HashMap<>();
    Long lastval;
    final Map<List<Object>, Integer> advisory = new HashMap<>();
}

/** what a statement execution sees */
final class Ctx {
    Object[] params = new Object[1];      // 1-based
    Map<Integer, Type> paramTypes = Map.of();
    Object now;
    Object returnKeys;                    // Boolean.TRUE or List<String> of column names
    Session session;
    Db db;
    HashMap<Object, Object> subqueryCache = new HashMap<>();
    Outer outer;
    Map<Object, List<Object[]>> worktables = Map.of();

    static final Ctx EMPTY = new Ctx();
    static final Object[] NO_ROW = new Object[0];

    Ctx copy() {
        Ctx c = new Ctx();
        c.params = params; c.paramTypes = paramTypes; c.now = now; c.returnKeys = returnKeys; c.session = session;
        c.db = db; c.subqueryCache = subqueryCache; c.outer = outer; c.worktables = worktables;
        return c;
    }

    Ctx withOuter(Object[] row) {
        Ctx c = copy();
        c.outer = new Outer(row, outer);
        return c;
    }

    Ctx withDb(Db d) {
        Ctx c = copy();
        c.db = d;
        return c;
    }

    Ctx withWorktable(Object k, List<Object[]> rows) {
        Ctx c = copy();
        Map<Object, List<Object[]>> w = new HashMap<>(worktables);
        w.put(k, rows);
        c.worktables = w;
        return c;
    }

    Object param(int i) { return i < params.length ? params[i] : null; }

    /** computes a value once per statement execution */
    @SuppressWarnings("unchecked")
    <T> T perExecution(Object k, java.util.function.Supplier<T> compute) {
        if (subqueryCache.containsKey(k)) return (T) subqueryCache.get(k);
        T v = compute.get();
        subqueryCache.put(k, v);
        return v;
    }
}

/** one output column of a plan */
final class Out {
    final String label;
    final String table;
    final Type type;
    final Ex f;

    Out(String label, String table, Type type, Ex f) { this.label = label; this.table = table; this.type = type; this.f = f; }
}

/** a result set's columns and rows */
final class Result {
    final List<String> labels;
    final List<String> tables;
    final List<Type> types;
    final List<Object[]> rows;

    Result(List<String> labels, List<String> tables, List<Type> types, List<Object[]> rows) {
        this.labels = labels; this.tables = tables; this.types = types; this.rows = rows;
    }

    static Type resultType(Type t, List<Object[]> rows, int i) {
        if (t == Type.DYNAMIC) {
            for (Object[] r : rows) if (r[i] != null) return Values.valueType(r[i]);
            return Type.TEXT;
        }
        return t == Type.UNKNOWN ? Type.TEXT : t;
    }

    static Result of(List<Out> outs, List<Object[]> data) {
        List<String> labels = new ArrayList<>(), tables = new ArrayList<>();
        List<Type> types = new ArrayList<>();
        for (int i = 0; i < outs.size(); i++) {
            Out o = outs.get(i);
            labels.add(o.label);
            tables.add(Names.bare(o.table));
            types.add(resultType(o.type, data, i));
        }
        return new Result(labels, tables, types, data);
    }
}

/** what executing a statement produced */
final class Outcome {
    Db db;
    long updateCount = -1;
    Result result;
    List<Change> changes = List.of();

    Outcome(Db db) { this.db = db; }

    static Outcome ddl(Db db) {
        Outcome o = new Outcome(db);
        o.updateCount = 0;
        return o;
    }
}

/** rows a statement removed from and added to a table */
final class Change {
    final String table;
    final String op;
    final List<Object[]> removed;
    final List<Object[]> added;

    Change(String table, String op, List<Object[]> removed, List<Object[]> added) {
        this.table = table; this.op = op; this.removed = removed; this.added = added;
    }
}
